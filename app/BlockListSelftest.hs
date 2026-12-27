-- | blocklist-selftest (lane-NET 2026-12-22): Viewer.AccountBlockList against packet bytes built here from the message
-- template. No grid, socket, engine or GPU; < 1 s.
--
-- --neg-ignore-empty   the "you block nobody" answer is thrown away, as a viewer that only knows MuteListUpdate would:
--                      the account then never gets a loaded list (exit 1 with FAIL lines is the expected outcome)
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef
import Data.List (foldl')
import Data.Maybe (fromJust)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure)

import LLCommon.UUID (LLUUID, nullUUID, uuidBytes, uuidFromString)
import Viewer.AccountBlockList

me, sess, ann, bob, thing, grp :: LLUUID
me    = u "11111111-2222-3333-4444-555555555555"
sess  = u "99999999-2222-3333-4444-555555555555"
ann   = u "aaaaaaaa-0000-0000-0000-000000000001"
bob   = u "bbbbbbbb-0000-0000-0000-000000000002"
thing = u "cccccccc-0000-0000-0000-000000000003"
grp   = u "dddddddd-0000-0000-0000-000000000004"

u :: String -> LLUUID
u = fromJust . uuidFromString

listFile :: BS.ByteString
listFile = BS.concat
  [ TE.encodeUtf8 (T.pack "1 aaaaaaaa-0000-0000-0000-000000000001 Ann J\246rg|0\n")
  , BS8.pack "1 bbbbbbbb-0000-0000-0000-000000000002 Bob Resident|1\r\n"
  , BS8.pack "2 cccccccc-0000-0000-0000-000000000003 Spam Thing|\n\n"
  , BS8.pack "3 dddddddd-0000-0000-0000-000000000004 Loud Group|0\n"
  , BS8.pack "0 00000000-0000-0000-0000-000000000000 Old Name|\n"
  , BS8.pack "???\n" ]

wanted :: [BlockEntry]
wanted = [ BlockEntry BlockAgent (Just ann) (T.pack "Ann J\246rg") 0
         , BlockEntry BlockAgent (Just bob) (T.pack "Bob Resident") 1
         , BlockEntry BlockObject (Just thing) (T.pack "Spam Thing") 0
         , BlockEntry BlockGroup (Just grp) (T.pack "Loud Group") 0
         , BlockEntry BlockByName Nothing (T.pack "Old Name") 0 ]

-- | Run events (time, event); every request gets transfer id 77.
play :: [(Double, BlockIn)] -> (BlockFetch, [BlockOut])
play = foldl' (\(st, outs) (t, ev) -> let (st', o) = stepBlocks me t 77 ev st in (st', outs ++ o)) (blockFetchStart, [])

xfer :: Word64 -> Word32 -> BS.ByteString -> BlockIn
xfer i n body = case readXferPacket (BS.concat [le 8 (fromIntegral i), le 4 (fromIntegral n), le 2 (BS.length body), body]) of
  Just (a, b, c) -> BiXfer a b c
  Nothing -> error "own packet refused"

le :: Int -> Int -> BS.ByteString
le n v = BS.pack [fromIntegral (v `div` (256 ^ k)) | k <- [0 .. n - 1]]

lastBit :: Word32
lastBit = 0x80000000

main :: IO ()
main = do
  neg <- elem "--neg-ignore-empty" <$> getArgs
  fails <- newIORef (0 :: Int)
  oks <- newIORef (0 :: Int)
  let check name ok = do
        putStrLn ((if ok then "ok   " else "FAIL ") ++ name)
        modifyIORef' (if ok then oks else fails) (+ 1)
      size = le 4 (BS.length listFile)
      (p0, rest) = BS.splitAt 60 listFile
      (p1, p2) = BS.splitAt 60 rest
      upd = maybe BiTick (uncurry BiUpdate) (readMuteListUpdate (BS.concat [uuidBytes me, BS.pack [9], BS8.pack "mute.txt\0"]))
      empt = case readGenericMethod (BS.concat [BS.replicate 48 0, BS.pack [14], BS8.pack "emptymutelist\0", BS.replicate 16 0]) of
        Just m | m == BS8.pack "emptymutelist" && not neg -> BiEmpty
        _ -> BiTick
      start = [(0, BiStart), (1, upd)]
      full = start ++ [(2, xfer 77 0 (size <> p0)), (3, xfer 77 1 p1), (4, xfer 77 (2 + lastBit) p2)]
      loaded = BlockListLoaded wanted
      nowOf = blockListNow . fst
      isOut (BlockListUnavailable _) = True
      isOut _ = False
  check "an account that blocks nobody has a LOADED, empty list" (play [(0, BiStart), (1, empt)] `seqEq` (BlockListLoaded [], [BoAsk, BoLoaded [] 0]))
  unless neg $ do
    check "file: kinds, names, flags, by-name, CRLF, one unreadable line" (parseBlockFile listFile == (wanted, 1))
    check "people: Ann blocked, Bob has the text exception, no objects or groups" (blockedPeople wanted == Set.fromList [ann])
    check "a broken id keeps the name" (parseBlockFile (BS8.pack "1 not-an-id Cy Person|0\n")
           == ([BlockEntry BlockByName Nothing (T.pack "Cy Person") 0], 0))
    check "whole exchange: ask, request the file, confirm each packet, load" (play full `seqEq`
      (loaded, [BoAsk, BoRequestFile 77 (BS8.pack "mute.txt"), BoConfirm 77 0, BoConfirm 77 1, BoConfirm 77 2, BoLoaded wanted 1]))
    check "a resent packet is confirmed again, not added twice" (nowOf (play (start ++
      [(2, xfer 77 0 (size <> p0)), (2, xfer 77 0 (size <> p0)), (3, xfer 77 1 p1), (4, xfer 77 (2 + lastBit) p2)])) == loaded)
    check "a resent last packet after loading is confirmed again" (drop 6 (snd (play (full ++ [(5, xfer 77 (2 + lastBit) p2)]))) == [BoConfirm 77 2])
    check "packets of another transfer and packets from the future are ignored" (nowOf (play (start ++
      [(2, xfer 78 lastBit (size <> p0)), (2, xfer 77 (1 + lastBit) p1)])) == BlockListPending)
    check "an answer for another account is ignored" (snd (play [(0, BiStart), (1, BiUpdate ann (BS8.pack "x"))]) == [BoAsk])
    check "the file name loses its folders" (last (snd (play [(0, BiStart), (1, BiUpdate me (BS8.pack "..\\a/b.txt"))])) == BoRequestFile 77 (BS8.pack "b.txt"))
    check "no answer: 3 asks, then unavailable, never 'empty'" (let r = play ((0, BiStart) : [(t, BiTick) | t <- [1 .. 60]]) in
      isOut (nowOf r) && length (filter (== BoAsk) (snd r)) == 3 && length (snd r) == 4)
    check "a transfer that stops is asked for again" (last (snd (play (start ++ [(2, xfer 77 0 (size <> p0)), (12, BiTick)]))) == BoAsk)
    check "a broken-off transfer is asked for again" (last (snd (play (start ++ [(2, BiAbort 77)]))) == BoAsk)
    check "an answer after giving up still loads" (nowOf (play ([(0, BiStart)] ++ [(t, BiTick) | t <- [1 .. 60]] ++ [(70, BiEmpty)])) == BlockListLoaded [])
    check "'use your copy' without a copy = unavailable" (isOut (nowOf (play [(0, BiStart), (1, BiUseCached)])))
    check "asked once per login" (length (snd (play [(0, BiStart), (1, BiStart), (2, BiEmpty), (3, BiStart)])) == 2)
    check "truncated packets are refused" (readXferPacket (BS.replicate 13 0) == Nothing && readXferPacket (le 8 77 <> le 4 0 <> le 2 9 <> le 4 0) == Nothing
      && readMuteListUpdate (uuidBytes me <> BS.pack [9, 65]) == Nothing && readGenericMethod (BS.replicate 48 0 <> BS.pack [5, 65]) == Nothing && readAbortXfer (le 7 0) == Nothing)
    check "bytes: MuteListRequest" (muteListRequestBody me sess == [0xFF, 0xFF, 1, 6] ++ BS.unpack (uuidBytes me <> uuidBytes sess) ++ [0, 0, 0, 0])
    check "bytes: RequestXfer" (requestXferBody 77 (BS8.pack "m.t") == [0xFF, 0xFF, 0, 156, 77, 0, 0, 0, 0, 0, 0, 0, 4, 109, 46, 116, 0, 4, 1, 0]
      ++ BS.unpack (uuidBytes nullUUID) ++ [0xFF, 0xFF])
    check "bytes: ConfirmXferPacket" (confirmXferBody 77 258 == [19, 77, 0, 0, 0, 0, 0, 0, 0, 2, 1, 0, 0])
    check "bytes: block / unblock" (drop 52 (updateEntryBody me sess ann (T.pack "A B")) == [4, 65, 32, 66, 0, 1, 0, 0, 0, 0, 0, 0, 0]
      && drop 52 (removeEntryBody me sess ann (T.pack "A B")) == [4, 65, 32, 66, 0]
      && take 4 (updateEntryBody me sess ann T.empty) == [0xFF, 0xFF, 1, 7] && take 4 (removeEntryBody me sess ann T.empty) == [0xFF, 0xFF, 1, 8])
  nOk <- readIORef oks
  nFail <- readIORef fails
  let verdict = " passed=" ++ show nOk ++ " failed=" ++ show nFail
  if nFail == 0 then putStrLn ("[BLOCKLIST-SELFTEST] PASS" ++ verdict)
                else putStrLn ("[BLOCKLIST-SELFTEST] FAIL" ++ verdict) >> exitFailure
  where seqEq (st, outs) (l, outs') = blockListNow st == l && outs == outs'
