-- | QuickCheck properties for the log masks that cut a stream address down to
-- scheme + host (+ port): 'redactStreamUrl' (one address) and 'redactUrlsIn' (every
-- address inside free text). Imports only Viewer.LaunchManifest and QuickCheck, so it
-- runs anywhere the pure module compiles; Viewer.Properties runs the same list in the
-- @properties@ test-suite.
--
-- The secret-marker generators put the word SECRET into the user name / password,
-- the path, the query and the fragment of an address (and nowhere else), then check
-- that no output ever contains it, for well-formed and malformed addresses alike.
module Viewer.LogMaskProperties
  ( logMaskProperties
  , prop_streamUrl_keepsOrigin
  , prop_streamUrl_neverLeaks
  , prop_streamUrl_anyText
  , prop_streamUrl_regressions
  , prop_urlsIn_neverLeaks
  , prop_urlsIn_noAddressUnchanged
  , prop_negctrl_capUrlKeepsUserinfo
  ) where

import Data.List (isInfixOf)
import Test.QuickCheck
import Viewer.LaunchManifest (redactCapUrl, redactStreamUrl, redactUrlsIn)

-- | (name, property) in the shape test/Main.hs and Viewer.Properties run.
logMaskProperties :: [(String, Property)]
logMaskProperties =
  [ ("streamUrl_keepsOrigin",          property prop_streamUrl_keepsOrigin)
  , ("streamUrl_neverLeaks",           property prop_streamUrl_neverLeaks)
  , ("streamUrl_anyText",              property prop_streamUrl_anyText)
  , ("streamUrl_regressions",          property prop_streamUrl_regressions)
  , ("urlsIn_neverLeaks",             property prop_urlsIn_neverLeaks)
  , ("urlsIn_noAddressUnchanged",      property prop_urlsIn_noAddressUnchanged)
  , ("negctrl_capUrlKeepsUserinfo",    property prop_negctrl_capUrlKeepsUserinfo)
  ]

secret :: String
secret = "SECRET"

-- ---------------------------------------------------------------------------
-- Generators

schemeG :: Gen String
schemeG = elements ["http", "https", "HTTP", "Https", "icy", "rtsp", "mms", "ftp", "a+b.c-d", "x1"]

regNameG :: Gen String
regNameG = do
  labels <- listOf1 (listOf1 (elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ "-_")))
  pure (foldr1 (\a b -> a ++ "." ++ b) (take 4 labels))

ipv4G :: Gen String
ipv4G = do
  ns <- vectorOf 4 (choose (0, 255 :: Int))
  pure (foldr1 (\a b -> a ++ "." ++ b) (map show ns))

ipv6G :: Gen String
ipv6G = do
  groups <- choose (1, 8)
  hs <- vectorOf groups (choose (1, 4) >>= \n -> vectorOf n (elements "0123456789abcdefABCDEF"))
  compress <- arbitrary
  let body = foldr1 (\a b -> a ++ ":" ++ b) hs
  pure ("[" ++ (if compress then "::" ++ body else body) ++ "]")

hostG :: Gen String
hostG = oneof [regNameG, ipv4G, ipv6G]

portG :: Gen String
portG = oneof [pure "", (\p -> ':' : show p) <$> choose (0, 65535 :: Int)]

-- | A user name / password: RFC 3986 lets it hold anything but @/ ? #@ unescaped (and a
-- browser treats a backslash as @/@), so the adversarial pieces cover the rest: extra
-- \@ signs, colons, brackets, percent escapes, spaces, non-ASCII letters.
userinfoG :: Gen String
userinfoG = do
  a <- piecesG userPieces
  b <- piecesG userPieces
  pure (a ++ secret ++ b ++ "@")
  where
    userPieces = ["u", "user", ":", "pa:ss", "@", "%40", "[", "]", "::1", "\233", "\26085\26412", " ", "+", "!$&'()*,;=", "~", "host.example.com", ":8000"]

-- | What follows the authority: a path, a query and / or a fragment, each holding the
-- secret word, with more \@ signs and delimiters thrown in.
tailG :: [String] -> Gen String
tailG extra = do
  sep <- elements ["/", "?", "#", "\\", "/?", "?#", "//"]
  t <- piecesG (["/" ++ secret, "?k=" ++ secret, "#" ++ secret, "@", "x@y", "a/b", "&tok=" ++ secret, "\233", "%2F", "?", "#"] ++ extra)
  pure (sep ++ secret ++ t)

piecesG :: [String] -> Gen String
piecesG pool = concat <$> listOf (elements pool)

-- ---------------------------------------------------------------------------
-- Properties

-- | A well-formed address keeps exactly its scheme, host and port: user name,
-- password, path, query and fragment are gone. A tail with an \@ before any @?@ or @#@
-- is left out: the masker reads everything up to that \@ as a user name on purpose
-- (see 'redactStreamUrl'), so its host is not this one; 'prop_streamUrl_neverLeaks'
-- still covers those tails.
prop_streamUrl_keepsOrigin :: Property
prop_streamUrl_keepsOrigin = withMaxSuccess 50000 $
  forAll schemeG $ \sch -> forAll hostG $ \host -> forAll portG $ \port ->
  forAll (oneof [pure "", userinfoG]) $ \user ->
  forAll (oneof [pure "", tailG [] `suchThat` noAtBeforeQuery]) $ \rest ->
    let url = sch ++ "://" ++ user ++ host ++ port ++ rest
    in counterexample url (redactStreamUrl url === sch ++ "://" ++ host ++ port)

-- | Any address-like text, malformed included (no scheme, one slash, a backslash
-- separator, a junk host, a junk port, a leading prefix): the secret word in the user
-- name, password, path, query or fragment never reaches the output.
prop_streamUrl_neverLeaks :: Property
prop_streamUrl_neverLeaks = withMaxSuccess 50000 $
  forAll (adversarialUrlG [" ", "\t"]) $ \url ->
    let out = redactStreamUrl url
    in counterexample (url ++ "  ->  " ++ out) (not (secret `isInfixOf` out) && shapeOk out)

-- | Any text at all (QuickCheck's own strings, unicode included): the function is
-- total and its answer is @<none>@, @<unparsed>@ or @scheme://host[:port]@ with no
-- \@, @/@, @?@, @#@ or backslash after the @://@, so it cannot hold a user name, a path
-- or a query.
prop_streamUrl_anyText :: Property
prop_streamUrl_anyText = withMaxSuccess 50000 $
  forAll (oneof [arbitrary, listOf (elements "@:/?#\\[]%. aZ09\233\26085"), adversarialUrlG []]) $ \s ->
    let out = redactStreamUrl s
    in counterexample (s ++ "  ->  " ++ out) (length out >= 0 && shapeOk out)

-- | Fixed cases. The first is the BoxName QC counterexample on 957f2e6da (2026-12-18,
-- @QC-REPLAY logMask_streamUrl_neverLeaks seed="SMGen 875096727284668597
-- 15048336092213035001" size=6@): the old rule printed @icy105.160.55.254:\/\/SECRET@.
-- The generator no longer draws that shape (see 'adversarialUrlG'), so it lives here.
-- The second is the case the conservative rule is for: a password holding a @/@.
-- The third: an \@ after the @?@ is query text, not a user name.
prop_streamUrl_regressions :: Property
prop_streamUrl_regressions = once $ conjoin
  [ counterexample (u ++ "  ->  " ++ redactStreamUrl u ++ "  (want " ++ w ++ ")") (redactStreamUrl u == w)
  | (u, w) <-
      [ ("  icy105.160.55.254://SECRET/SECRET@\233a/b%2F?k=SECRET", "<unparsed>")
      , ("http://alice:12/34@stream.example.com:8000/live", "http://stream.example.com:8000")
      , ("http://stream.example.com:80/p?a=b@c", "http://stream.example.com:80")
      ]
  ]

-- | An address inside free text (a raw reply, a request body as 'show' writes it):
-- the secret word never survives, and the text around the address is kept. Like
-- 'prop_streamUrl_keepsOrigin', the exact-origin half leaves out tails with an \@
-- before any @?@ or @#@.
prop_urlsIn_neverLeaks :: Property
prop_urlsIn_neverLeaks = withMaxSuccess 3000 $
  forAll textG $ \before -> forAll textG $ \after ->
  forAll schemeG $ \sch -> forAll hostG $ \host -> forAll portG $ \port ->
  forAll (oneof [pure "", userinfoNoStopG]) $ \user ->
  forAll (tailNoStopG `suchThat` noAtBeforeQuery) $ \rest ->
  forAll (elements [(" ", " "), ("\"", "\""), ("\\\"", "\\\""), ("<", ">"), ("(", " )")]) $ \(open, close) ->
    let url  = sch ++ "://" ++ user ++ host ++ port ++ rest
        text = before ++ open ++ url ++ close ++ after
        out  = redactUrlsIn text
    in counterexample (text ++ "  ->  " ++ out)
         (not (secret `isInfixOf` out)
            && (open ++ sch ++ "://" ++ host ++ port ++ close) `isInfixOf` out)
  where
    textG = listOf (elements "abc XYZ 0123 .,;:=()[]{}\233") -- no "://", no secret
    userinfoNoStopG = (\a b -> a ++ secret ++ b ++ "@") <$> piecesG ups <*> piecesG ups
    ups = ["u", ":", "pa:ss", "@", "%40", "[", "]", "+", "!$&()*,;=", "~", "\233"]
    tailNoStopG = do
      sep <- elements ["/", "?", "#", "/?"]
      t <- piecesG ["/" ++ secret, "?k=" ++ secret, "#" ++ secret, "@", "x@y", "a/b", "&tok=" ++ secret, "%2F", "\233"]
      pure (sep ++ secret ++ t)

-- | Text with no @://@ in it comes back unchanged.
prop_urlsIn_noAddressUnchanged :: Property
prop_urlsIn_noAddressUnchanged = withMaxSuccess 2000 $
  forAll (arbitrary `suchThat` (not . ("://" `isInfixOf`))) $ \s -> redactUrlsIn s === s

-- | NEGCTRL: the same never-leaks check, run on the capability-URL printer
-- ('redactCapUrl', which stops at the first @/@ and so keeps a user name and password),
-- MUST fail; if it passed, the generator would not be exercising user names at all.
prop_negctrl_capUrlKeepsUserinfo :: Property
prop_negctrl_capUrlKeepsUserinfo = expectFailure $ withMaxSuccess 5000 $
  forAll (adversarialUrlG []) $ \url -> not (secret `isInfixOf` redactCapUrl url)

-- | The malformed-address generator: a prefix, a scheme or a junk word, the right or a
-- wrong separator, maybe a user name / password holding the secret, a host or junk,
-- a port or junk, then a path / query / fragment holding the secret.
adversarialUrlG :: [String] -> Gen String
adversarialUrlG extraTail = do
  prefix <- elements ["", " ", "  ", "\t", "x", "1", "@", "//", "http:", "a b"]
  sch    <- oneof [schemeG, piecesG ["h", "t", "p", "1", "+", ".", "-", "\233", "@", ":"]]
  colon  <- frequency [(6, pure "://"), (1, elements [":/", "//", ":\\\\", "", ":///", ":@//", "::"])]
  user   <- oneof [pure "", userinfoG]
  host   <- oneof [hostG, piecesG ["h", ".", "-", "[", "]", ":", "::1", "\233", "\26085", " ", "%", "80", "@", "x", "[::1"]]
  port   <- elements ["", ":80", ":", ":abc", ":99999", ":8000", ":-1", ": 80"]
  rest   <- oneof [pure "", tailG extraTail]
  let front = prefix ++ sch ++ colon ++ user ++ host ++ port
  -- A tail whose leading slashes finish a "://" (front ending ":" + "//", or ":/" + "/")
  -- builds a WELL-FORMED address whose host is the tail's own marker: "icy://SECRET",
  -- "icy105.160.55.254://SECRET". No masker that prints the host can pass that, so the
  -- draw is redone (2026-12-18; the one such draw QC found is a fixed case in
  -- 'prop_streamUrl_regressions').
  if "://" `isInfixOf` (lastTwo front ++ take 2 rest)
    then adversarialUrlG extraTail
    else pure (front ++ rest)
  where
    lastTwo s = drop (length s - 2) s

-- | No \@ before the first @?@ or @#@: the masker's user-name rule does not reach into it.
noAtBeforeQuery :: String -> Bool
noAtBeforeQuery t = '@' `notElem` takeWhile (`notElem` "?#") t

-- | @<none>@, @<unparsed>@, or @scheme://host[:port]@ whose part after @://@ holds none
-- of the characters that would start a user name, a path, a query or a fragment.
shapeOk :: String -> Bool
shapeOk out
  | out `elem` ["<none>", "<unparsed>"] = True
  | otherwise = case breakOn "://" out of
      Just (sch, hp) -> not (null sch) && not (null hp) && all (`notElem` "@/?#\\ ") hp
      Nothing -> False
  where
    breakOn pat s = go [] s
      where
        go acc rest@(c : cs)
          | take (length pat) rest == pat = Just (reverse acc, drop (length pat) rest)
          | otherwise = go (c : acc) cs
        go _ [] = Nothing
