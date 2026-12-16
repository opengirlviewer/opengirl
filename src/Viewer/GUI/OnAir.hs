{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.GUI.OnAir — live now-playing, from the stream itself.
--
-- The audio worker reads Shoutcast\/Icecast in-band metadata off the parcel
-- music stream as it decodes it (see "Audio.Icy") and reports every change up
-- its stdout pipe. This module is the viewer end of that: once a frame it
-- drains what the worker reported and turns it into the state the On Air panel
-- renders, one run-log line, and — unless the user turned it off — one line in
-- nearby chat when the track changes.
--
-- Why in-band rather than the stats poller in "Viewer.GUI.DJStats": the poller
-- needs the station to expose a stats page (many clubs' servers do not, or hide
-- it), and even when it works it is a 15-second poll. The metadata block is
-- universal and arrives on the track change itself.
module Viewer.GUI.OnAir (pumpOnAirMetadata) where

import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import Control.Monad (when, unless)
import Data.Time.Clock (getCurrentTime, diffUTCTime)
import System.IO (hFlush, stdout)

import Audio.WorkerClient (AudioWorker, IcyUpdate(..), workerDrainIcy)
import Viewer.GUI.PanelState
  ( GUIState(..), DJState(..), guiAddChat )

-- | Shortest gap between two now-playing lines in nearby chat.
--
-- Stations that bracket every advert with its own title can otherwise produce a
-- burst; the panel still updates instantly, only the chat line is paced.
notifyMinGapSecs :: Double
notifyMinGapSecs = 10

-- | How many past titles the On Air "recently played" list keeps.
historyCap :: Int
historyCap = 12

-- | Drain the audio worker's ICY reports into the On Air state. Call once per
-- frame, whether or not the panel is open — the chat line and the run log are
-- wanted either way, and an undrained queue is just stale data.
--
-- Cheap in the normal case: one IORef swap that yields the empty list.
{-# INLINE pumpOnAirMetadata #-}
pumpOnAirMetadata :: GUIState -> AudioWorker -> IO ()
pumpOnAirMetadata gs aw = do
  let dj = gsDJ gs
  -- A new parcel (or a teleport) means a different station. Clear first, so the
  -- previous club's name and track can never sit under the new one's stream
  -- during the fade-out + reconnect window.
  curUrl  <- readIORef (gsParcelMusicURL gs)
  lastUrl <- readIORef (djIcyUrl dj)
  when (curUrl /= lastUrl) $ do
    writeIORef (djIcyUrl dj)       curUrl
    writeIORef (djIcyOk dj)        False
    writeIORef (djStation dj)      T.empty
    writeIORef (djGenre dj)        T.empty
    writeIORef (djStationUrl dj)   T.empty
    writeIORef (djNowPlaying dj)   T.empty
    writeIORef (djLastNotified dj) T.empty
  ups <- workerDrainIcy aw
  mapM_ (applyIcy gs dj) ups

-- | Apply one reported change.
applyIcy :: GUIState -> DJState -> IcyUpdate -> IO ()
applyIcy _gs dj (IcyStation metaint br name genre url) = do
  writeIORef (djStation dj)    name
  writeIORef (djGenre dj)      genre
  writeIORef (djStationUrl dj) url
  when (br > 0) $ writeIORef (djBitrate dj) br
  -- metaint == 0 means this server answered our Icy-MetaData: 1 with nothing.
  -- Then the stats poller stays in charge of the title and must not be muted.
  writeIORef (djIcyOk dj) (metaint > 0)
  putStrLn $ "[ICY] station='" ++ T.unpack name ++ "' metaint=" ++ show metaint
  hFlush stdout

applyIcy gs dj (IcyTitle title) = do
  old <- readIORef (djNowPlaying dj)
  when (title /= old) $ do
    writeIORef (djNowPlaying dj) title
    unless (T.null title) $
      modifyIORef' (djTrackHistory dj) (\h -> take historyCap (title : h))
    putStrLn $ "[ICY] title='" ++ T.unpack title ++ "'"
    hFlush stdout
    unless (T.null title) $ maybeChatLine gs dj title

-- | Put the track in nearby chat, unless the user opted out or the last line
-- was too recent. Local only — nothing is sent to the region (that is the
-- separate, opt-in "Announce" button on the DJ tab).
maybeChatLine :: GUIState -> DJState -> Text -> IO ()
maybeChatLine gs dj title = do
  on <- readIORef (djChatNotify dj)
  when on $ do
    prev <- readIORef (djLastNotified dj)
    when (title /= prev) $ do
      now  <- getCurrentTime
      last' <- readIORef (djLastNotifyAt dj)
      let gap = realToFrac (diffUTCTime now last') :: Double
      when (gap >= notifyMinGapSecs) $ do
        writeIORef (djLastNotified dj) title
        writeIORef (djLastNotifyAt dj) now
        -- Chat type 0 + a bracketed sender is the viewer's system/notification
        -- row: it gets the "* " badge and the system tint, it is never hidden by
        -- the chat-type filter, and — unlike a say row — the sender does not
        -- become a click-to-find-resident button. "[Music]" is not a person.
        guiAddChat gs "[Music]" ("\9834 " ++ T.unpack title) 0
