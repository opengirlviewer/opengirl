-- | Group IM session titles (lane C, 2026-09-28; owner: group tabs were named after the first speaker).
-- Properties of 'Viewer.GUI.GroupTitle', the rule 'guiAddGroupIMMessage' and 'guiRetitleGroupSessions' apply:
--   1. a group in the member's groups list titles its session with the group NAME, whatever hex case the list
--      spells the id in, for a new session and an existing one alike;
--   2. a group not (yet) in the list: a NEW session is titled with the group id, an existing session keeps its
--      title (so a later line never re-titles it);
--   3. a list entry with an empty name does not count as known;
--   4. an id-titled session is upgraded to the name once the list has the group (retitle on list write);
--   5. a session's title over any sequence of incoming lines never depends on who spoke: the sender is not an
--      input of the rule, so simulating arrivals from arbitrary speakers yields the same title as with no
--      speaker at all, and it is never a speaker's name unless the group is literally named that.
module Main (main) where

import qualified OpenGirl.Env
import qualified Data.ByteString as BS
import Data.Char (toUpper)
import qualified Data.Text as T
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck
import LLCommon.UUID (LLUUID(..), uuidToString)
import Viewer.GUI.GroupTitle

newtype Key = Key BS.ByteString deriving Show
instance Arbitrary Key where
  arbitrary = Key . BS.pack <$> vectorOf 16 arbitrary

newtype Name = Name String deriving Show
instance Arbitrary Name where
  arbitrary = Name <$> listOf1 (elements (['a'..'z'] ++ ['A'..'Z'] ++ " '[]-"))

idOf :: BS.ByteString -> String
idOf k = uuidToString (LLUUID k)

-- the list may spell the id upper- or lower-case
spell :: Bool -> BS.ByteString -> String
spell upper k = (if upper then map toUpper else id) (idOf k)

prop_knownNameTitles :: Key -> Name -> Bool -> [(Key, Name)] -> Maybe Name -> Bool
prop_knownNameTitles (Key k) (Name n) upper others existing =
  let groups = [ (idOf o, on) | (Key o, Name on) <- others, o /= k ] ++ [(spell upper k, n)]
      ex = fmap (\(Name e) -> T.pack e) existing
  in groupSessionTitleAfter groups k ex == T.pack n

prop_unknownFallsBack :: Key -> [(Key, Name)] -> Maybe Name -> Bool
prop_unknownFallsBack (Key k) others existing =
  let groups = [ (idOf o, on) | (Key o, Name on) <- others, o /= k ]
  in case existing of
       Nothing       -> groupSessionTitleAfter groups k Nothing == T.pack (idOf k)
       Just (Name e) -> groupSessionTitleAfter groups k (Just (T.pack e)) == T.pack e

prop_emptyNameNotKnown :: Key -> Bool
prop_emptyNameNotKnown (Key k) =
  knownGroupTitle [(idOf k, "")] k == Nothing
    && groupSessionTitleAfter [(idOf k, "")] k Nothing == T.pack (idOf k)

prop_retitleUpgrades :: Key -> Name -> Bool
prop_retitleUpgrades (Key k) (Name n) =
  let before = groupSessionTitleAfter [] k Nothing            -- first line arrives before the list
      after  = groupSessionTitleAfter [(idOf k, n)] k (Just before)
  in before == T.pack (idOf k) && after == T.pack n

-- A stream of lines from arbitrary speakers, the list arriving part-way (or never).
prop_neverTheSpeaker :: Key -> Name -> [Name] -> Int -> Bool
prop_neverTheSpeaker (Key k) (Name groupName) speakers listAt =
  let listFor i = if i >= listAt then [(idOf k, groupName)] else []
      step (i, title) _speaker = (i + 1, Just (groupSessionTitleAfter (listFor i) k title))
      (_, final) = foldl step (0 :: Int, Nothing) speakers
      expected | null speakers         = Nothing
               | listAt < length speakers = Just (T.pack groupName)
               | otherwise             = Just (T.pack (idOf k))
  in final == expected

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  let run :: Testable p => String -> p -> IO Bool
      run name p = do
        putStrLn ("[GROUPTITLE] " ++ name)
        r <- quickCheckWithResult stdArgs { maxSuccess = 2000 } p
        pure (isSuccess r)
  rs <- sequence
    [ run "known name titles the session (any id hex case, new or existing)" prop_knownNameTitles
    , run "unknown group: new session = group id, existing keeps its title" prop_unknownFallsBack
    , run "empty name in the list is not a known name" prop_emptyNameNotKnown
    , run "id-titled session upgrades once the list has the group" prop_retitleUpgrades
    , run "title over a stream of lines never depends on the speaker" prop_neverTheSpeaker
    ]
  if and rs then putStrLn "[GROUPTITLE] PASS" >> exitSuccess else putStrLn "[GROUPTITLE] FAIL" >> exitFailure
