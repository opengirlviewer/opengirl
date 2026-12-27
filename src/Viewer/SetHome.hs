{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | [SET-HOME] "Set Home Here" (the Quick Actions button and @/sethome@).
--
-- Until 2026-12-23 OpenGirl asked the grid to store "where I was last" instead of "my home" (place number 0 instead
-- of 1), gave the camera's place instead of the avatar's, put one byte too many at the end of the message, and then
-- said "Home location set" by itself (lane-HUNTH, WIRE-1). Now, the way the Second Life Viewer does it (LLAgent,
-- llagent.cpp:2486-2590, release 6.6.13):
--
--   * Place number 1 = home, our avatar's own place at its feet, half a metre inside the region at least, and the
--     direction it faces.
--   * It is a POST to the region's @HomeLocation@ capability. A region that does not offer it gets the older message
--     SetStartLocationRequest (Low 324) with the same content.
--   * OpenGirl only says that it asked. Whether the home is stored is the grid's word: the region sends an alert
--     (it shows as a notice, 'Viewer.AlertMessage'), and the capability's own answer is read here.
--
-- The home's place never goes to stdout: people send us their logs.
--
-- PIN_RENDER: 'homeSelfPlace' (reads the scene store, on a click). FREE: everything else; 'askHome' runs on a thread
-- of its own.
module Viewer.SetHome
  ( -- * What is asked for
    HomeSpot (..)
  , homeSpot
  , homeLocationId
  , homeCapName
  , homeRequestXml
  , homeStartMessage
    -- * The answer
  , HomeReply (..)
  , parseHomeReply
    -- * The words
  , homeAskedLine
  , homeNoPlaceLine
  , homeReplyLine
    -- * Live
  , HomeWires (..)
  , setHomeHere
  , homeSelfPlace
  , askHome
  ) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, try)
import Control.Monad (void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import qualified Network.HTTP.Types.Status as HT
import System.IO (hFlush, stdout)

import LLCommon.LLSD (LLSD (..))
import LLCommon.LLSDSerialize (deserialize, serializeXML)
import LLCommon.UUID (LLUUID)
import Viewer.RLVLocks (rlvChildWorldPos)
import qualified Viewer.ReplayHttpClient as HC
import Viewer.SceneFFI (cToSceneObject, sceneFindByUUID, sceneGetObject)
import Viewer.SceneTypes (SceneObject (..))

-- | A place to come home to, in region coordinates.
data HomeSpot = HomeSpot
  { hsPos  :: !(Float, Float, Float)   -- ^ at the avatar's feet
  , hsLook :: !(Float, Float, Float)   -- ^ the direction it faces, level, length 1
  } deriving (Eq, Show)

-- | From the avatar's centre, its height and the direction it faces (radians, 0 = east, a quarter turn = north).
-- Nothing when one of them is not a number yet.
homeSpot :: (Float, Float, Float) -> Float -> Float -> Maybe HomeSpot
homeSpot (x, y, z) height yaw
  | any bad [x, y, z, yaw] = Nothing
  | otherwise = Just HomeSpot
      { hsPos  = (inside x, inside y, max 0 (min 4096 (z - half)))
      , hsLook = (cos yaw, sin yaw, 0)
      }
  where
    bad v = isNaN v || isInfinite v
    inside = max 0.5 . min 255.5
    half | bad height || height <= 0 || height > 10 = 0   -- no usable height: the centre will do
         | otherwise = height / 2
{-# INLINE homeSpot #-}

-- | The grid keeps two places per account: 0 = where it was last, 1 = home.
homeLocationId :: Word32
homeLocationId = 1
{-# INLINE homeLocationId #-}

homeCapName :: String
homeCapName = "HomeLocation"
{-# INLINE homeCapName #-}

-- | The POST body.
homeRequestXml :: HomeSpot -> BS.ByteString
homeRequestXml s = serializeXML $ LLSDMap $ Map.singleton "HomeLocation" $ LLSDMap $ Map.fromList
  [ ("LocationId", LLSDInteger (fromIntegral homeLocationId))
  , ("LocationPos", vec (hsPos s))
  , ("LocationLookAt", vec (hsLook s))
  ]
  where
    vec (a, b, c) = LLSDMap $ Map.fromList [ ("X", real a), ("Y", real b), ("Z", real c) ]
    real = LLSDReal . realToFrac
{-# INLINE homeRequestXml #-}

-- | SetStartLocationRequest from its message number on: agent and session id (16 bytes each), then the place.
-- The region's name is left empty, the region knows its own.
homeStartMessage :: BS.ByteString -> BS.ByteString -> HomeSpot -> BS.ByteString
homeStartMessage agentId sessionId s = LBS.toStrict $ BSB.toLazyByteString $
     BSB.word32BE 0xFFFF0144                       -- Low 324
  <> BSB.byteString agentId <> BSB.byteString sessionId
  <> BSB.word8 1 <> BSB.word8 0                    -- SimName: one byte, the end mark
  <> BSB.word32LE homeLocationId
  <> vec (hsPos s) <> vec (hsLook s)
  where
    vec (a, b, c) = BSB.floatLE a <> BSB.floatLE b <> BSB.floatLE c
{-# INLINE homeStartMessage #-}

-- | What the capability answered.
data HomeReply
  = HomeSaved              -- ^ the grid says the home is stored
  | HomeRefused            -- ^ the grid answered, and it is not stored
  | HomeNoAnswer !String   -- ^ no usable answer (for the log)
  deriving (Eq, Show)

-- | HTTP status and body. @success@ comes as a boolean or as the text "true" (llagent.cpp:2554-2557). Pure.
parseHomeReply :: Int -> BS.ByteString -> HomeReply
parseHomeReply status body
  | status >= 400 && status < 500 = HomeRefused
  | status < 200 || status >= 300 = HomeNoAnswer ("HTTP " ++ show status)
  | otherwise = case deserialize (stripXmlDecl body) of
      Right (LLSDMap top) -> case Map.lookup "success" top of
        Just (LLSDBool ok)   -> verdict ok
        Just (LLSDString s) -> verdict ("true" `isPrefixOf` s)
        _                    -> HomeNoAnswer "the answer does not say whether it worked"
      Right _ -> HomeNoAnswer "the answer was not a map"
      Left _  -> HomeNoAnswer "the answer was not readable"
  where
    verdict ok = if ok then HomeSaved else HomeRefused
    -- the same strip as Viewer.Maturity: our LLSD reader does not take <?xml ...?>
    stripXmlDecl b
      | "<?xml" `BS8.isPrefixOf` b = BS8.dropWhile isSpace (BS8.drop 1 (BS8.dropWhile (/= '>') b))
      | otherwise = BS8.dropWhile isSpace b

-- | Right after the click. It must not sound as if the home were stored.
homeAskedLine :: Text
homeAskedLine = "Asked Second Life to set your home here."

homeNoPlaceLine :: Text
homeNoPlaceLine = "OpenGirl does not know yet where your avatar is, so it asked for nothing. Please try again in a moment."

-- | The line for an answer, and whether it is bad news (then it is shown as a notice of its own; the good news comes
-- as the region's notice).
homeReplyLine :: HomeReply -> (Text, Bool)
homeReplyLine r = case r of
  HomeSaved      -> ("Second Life has set your home here.", False)
  HomeRefused    -> ("Second Life did not set your home here.", True)
  HomeNoAnswer _ -> ("Second Life gave no clear answer, so your home may not be set. Please try again.", True)

-- | What the click works with (stand-ins in the test).
data HomeWires = HomeWires
  { hwPlace   :: IO (Maybe ((Float, Float, Float), Float))  -- ^ our avatar's centre in the region, and its height
  , hwYaw     :: IO Float                                    -- ^ the direction it faces ('homeSpot')
  , hwCap     :: IO (Maybe String)                           -- ^ the region's HomeLocation capability
  , hwAsk     :: String -> HomeSpot -> IO HomeReply          -- ^ the POST ('askHome')
  , hwMessage :: HomeSpot -> IO ()                           -- ^ the older message, for a region without it
  , hwShow    :: Bool -> Text -> IO ()                       -- ^ a line for the person; True = as a notice, too
  }

-- | The click, from start to end. PIN_RENDER, except the POST and its answer, which get a thread of their own.
setHomeHere :: HomeWires -> IO ()
setHomeHere w = do
  place <- hwPlace w
  yaw <- hwYaw w
  case place >>= \(centre, height) -> homeSpot centre height yaw of
    Nothing -> note "nothing asked, our avatar's place is not known" >> hwShow w True homeNoPlaceLine
    Just spot -> do
      cap <- hwCap w
      case cap of
        Just url -> do
          note "asked the region to store the home (HomeLocation)"
          hwShow w True homeAskedLine
          void $ forkIO $ do
            reply <- hwAsk w url spot
            note ("the region answered: " ++ show reply)
            let (line, bad) = homeReplyLine reply
            hwShow w bad line
        Nothing -> do
          note "asked the region to store the home (SetStartLocationRequest)"
          hwMessage w spot
          hwShow w True homeAskedLine
  where
    note s = putStrLn ("[HOME] " ++ s) >> hFlush stdout

-- | Our avatar's centre in the region and its height; on a seat, the place is worked out through the seat. Nothing
-- while the avatar or its seat is not in the scene. PIN_RENDER.
homeSelfPlace :: LLUUID -> IO (Maybe ((Float, Float, Float), Float))
homeSelfPlace me = do
  lid <- sceneFindByUUID me
  mSelf <- if lid == 0 then pure Nothing else object lid
  case mSelf of
    Nothing -> pure Nothing
    Just so
      | soParentID so == 0 -> pure (Just (place so, soScaleZ so))
      | otherwise -> do
          mSeat <- object (soParentID so)
          pure $ case mSeat of
            Just seat | soParentID seat == 0 ->
              Just ( rlvChildWorldPos (place seat) (soRotX seat, soRotY seat, soRotZ seat, soRotW seat) (place so)
                   , soScaleZ so )
            _ -> Nothing
  where
    object l = fmap cToSceneObject <$> sceneGetObject l
    place o = (soPosX o, soPosY o, soPosZ o)

-- | One POST, on the caller's thread. The capability's address never reaches the log.
askHome :: HC.Manager -> String -> HomeSpot -> IO HomeReply
askHome mgr url s = do
  r <- try $ do
    req0 <- HC.parseRequest url
    let req = req0
          { HC.method = "POST"
          , HC.requestBody = HC.RequestBodyBS (homeRequestXml s)
          , HC.requestHeaders = [ ("Content-Type", "application/llsd+xml"), ("Accept", "application/llsd+xml") ]
          , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000)
          }
    HC.httpLbs req mgr
  pure $ case r of
    Left (_ :: SomeException) -> HomeNoAnswer "the request did not reach the grid"
    Right resp -> parseHomeReply (HT.statusCode (HC.responseStatus resp)) (LBS.toStrict (HC.responseBody resp))
