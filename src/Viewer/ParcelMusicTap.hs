{-# LANGUAGE OverloadedStrings #-}
-- | Dependency-free hooks for the DJ panel's parcel music write. Viewer.ParcelMusic installs
-- them at login: EventQueue offers every ParcelProperties reply body, UdpCircuit offers
-- AlertMessage text and the position of every agent-parcel request, and the DJ panel reads
-- the view and calls the operations. Until they are installed every hook is a no-op and the
-- panel's buttons stay greyed.
module Viewer.ParcelMusicTap
  ( ParcelMusicOps(..)
  , ParcelMusicView(..)
  , LandView(..)
  , notOursHint
  , noMediaType
  , installParcelMusicHooks
  , offerParcelReply
  , noteAlertText
  , noteParcelRequestPos
  , parcelMusicView
  , parcelMusicCheck
  , parcelMusicApply
  , parcelMusicRestore
  , parcelMediaApply
  ) where

import Data.IORef
import qualified Data.Text as T
import Data.Word (Word64)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.LLSD (LLSD)

-- | The one hint both panels show on land that isn't ours (no rights check of ours, Envy R1).
notOursHint :: T.Text
notOursHint = "You don't own this land; a change only sticks if the owner gave you rights here."

-- | The land's media type means "no media type": empty, or the literal "none/none" a land
-- sends when no type is set (seen in our 10-24 shots). Display only: the Media tab's edit box
-- still holds the land's own value, so nothing is sent unless a person changes it.
noMediaType :: T.Text -> Bool
noMediaType t = let s = T.toLower (T.strip t) in T.null s || s == "none/none"

-- | The agent's land as the newest agent-parcel reply describes it, for the DJ panel's
-- Loop box and About Land > Media. Never a rights claim (Envy 10-24): the sim decides.
data LandView = LandView
  { lvLocalId      :: !Int
  , lvRegion       :: !Word64
  , lvName         :: !T.Text
  , lvMusicURL     :: !T.Text
  , lvMediaURL     :: !T.Text
  , lvMediaType    :: !T.Text
  , lvMediaDesc    :: !T.Text
  , lvMediaID      :: !T.Text
  , lvMediaWidth   :: !Int
  , lvMediaHeight  :: !Int
  , lvMediaLoop    :: !Bool
  , lvAutoScale    :: !Bool
  , lvObscureMedia :: !Bool
  , lvObscureMusic :: !Bool
  , lvOwnedByUs    :: !Bool   -- ^ only for the hint line
  } deriving (Eq, Show)

data ParcelMusicView = ParcelMusicView
  { pmvReady      :: !Bool    -- ^ installed (logged in)
  , pmvBusy       :: !Bool    -- ^ an operation is running
  , pmvCanRestore :: !Bool    -- ^ an old URL is saved for this session
  , pmvStatus     :: !T.Text  -- ^ the panel's status line ("" = none yet)
  , pmvLand       :: !(Maybe LandView)
  , pmvLandGen    :: !Int     -- ^ bumps each time the land view's values change
  }

data ParcelMusicOps = ParcelMusicOps
  { pmoCheck   :: IO ()                      -- ^ snapshot + restore card only, no write
  , pmoApply   :: T.Text -> T.Text -> IO ()  -- ^ listener URL, this session's source password (never published)
  , pmoRestore :: IO ()
  , pmoEdit    :: [(String, LLSD)] -> IO ()  -- ^ CAP key edits (media_loop, media_url, ...)
  , pmoView    :: IO ParcelMusicView
  }

{-# NOINLINE replyHook #-}
replyHook :: IORef (LLSD -> IO ())
replyHook = unsafePerformIO (newIORef (\_ -> pure ()))

{-# NOINLINE alertHook #-}
alertHook :: IORef (String -> IO ())
alertHook = unsafePerformIO (newIORef (\_ -> pure ()))

{-# NOINLINE posHook #-}
posHook :: IORef (Float -> Float -> IO ())
posHook = unsafePerformIO (newIORef (\_ _ -> pure ()))

{-# NOINLINE opsRef #-}
opsRef :: IORef (Maybe ParcelMusicOps)
opsRef = unsafePerformIO (newIORef Nothing)

installParcelMusicHooks :: (LLSD -> IO ()) -> (String -> IO ()) -> (Float -> Float -> IO ())
                        -> ParcelMusicOps -> IO ()
installParcelMusicHooks onReply onAlert onPos ops = do
  writeIORef replyHook onReply
  writeIORef alertHook onAlert
  writeIORef posHook onPos
  writeIORef opsRef (Just ops)

-- | Every ParcelProperties reply body (EventQueue thread). Cheap: one IORef read.
offerParcelReply :: LLSD -> IO ()
offerParcelReply body = readIORef replyHook >>= \h -> h body

-- | Every AlertMessage text (UDP thread).
noteAlertText :: String -> IO ()
noteAlertText msg = readIORef alertHook >>= \h -> h msg

-- | The x/y of every agent-parcel request, after it was sent (the sender's thread has
-- already forced both). One IORef read.
noteParcelRequestPos :: Float -> Float -> IO ()
noteParcelRequestPos x y = readIORef posHook >>= \h -> h x y

parcelMusicView :: IO ParcelMusicView
parcelMusicView = readIORef opsRef >>= maybe (pure (ParcelMusicView False False False "" Nothing 0)) pmoView

parcelMusicCheck :: IO ()
parcelMusicCheck = readIORef opsRef >>= maybe (pure ()) pmoCheck

parcelMusicApply :: T.Text -> T.Text -> IO ()
parcelMusicApply url password = readIORef opsRef >>= maybe (pure ()) (\o -> pmoApply o url password)

parcelMusicRestore :: IO ()
parcelMusicRestore = readIORef opsRef >>= maybe (pure ()) pmoRestore

-- | Change land settings (CAP keys: media_loop, media_url, ...): the same checked write as
-- the music, and only the keys whose value really changes may move.
parcelMediaApply :: [(String, LLSD)] -> IO ()
parcelMediaApply edits = readIORef opsRef >>= maybe (pure ()) (\o -> pmoEdit o edits)
