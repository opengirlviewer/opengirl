{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- Public Icecast admin/status HTTP endpoints. No redirects or credential logs.
-- Separate from the source connection, bounded responses, best-effort stats.
module Audio.Broadcast.Admin (runAdmin) where
import Audio.Broadcast.Protocol
import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Data.Scientific (toBoundedInteger)
import GHC.Clock
import Network.HTTP.Client
import Network.HTTP.Types.Status (statusCode)
import Network.URI (parseURI,uriPath)

trySync :: IO a -> IO (Either SomeException a)
trySync act = try act >>= \r -> case r of
  Left ex -> case fromException ex :: Maybe AsyncException of
    Just async -> throwIO async
    Nothing -> pure r
  _ -> pure r
runAdmin :: Int -> Profile -> T.Text -> TVar Snapshot -> TBQueue T.Text -> (Notice -> IO ()) -> IO ()
runAdmin gen profile password status titles emit = withManager defaultManagerSettings
    {managerResponseTimeout=responseTimeoutMicro 3000000,managerConnCount=1} $ \manager -> do
  let root="http://"++T.unpack (profileHost profile)++":"++show (profilePort profile)
      request path = do
        r <- parseRequest (root++path)
        pure r{redirectCount=0,responseTimeout=responseTimeoutMicro 3000000,checkResponse = \_ _ -> pure ()}
      readBounded req = withResponse req manager $ \response -> do
        unless (statusCode (responseStatus response)>=200 && statusCode (responseStatus response)<300) $
          throwIO (userError "Icecast admin HTTP refusal")
        let readMore n chunks = do
              bytes <- brRead (responseBody response)
              if B.null bytes then pure (B.concat (reverse chunks)) else do
                when (n+B.length bytes>262144) (throwIO (userError "Icecast response limit"))
                readMore (n+B.length bytes) (bytes:chunks)
        readMore 0 []
      update title = do
        base <- request "/admin/metadata"
        let req=applyBasicAuth (TE.encodeUtf8 (profileUser profile)) (TE.encodeUtf8 password) $
              setQueryString [("mode",Just "updinfo"),("mount",Just (TE.encodeUtf8 (profileMount profile)))
                             ,("song",Just (TE.encodeUtf8 (T.take 255 title)))] base
        body <- readBounded req
        unless (B.isInfixOf "<return>1</return>" body) (throwIO (userError "Icecast did not confirm title"))
      audience = do
        req <- request "/status-json.xsl"
        raw <- readBounded req
        value <- either (const (throwIO (userError "Icecast status JSON"))) pure (eitherDecodeStrict' raw)
        pure (listenersFor (profileMount profile) value)
      loop nextPoll = do
        s <- readTVarIO status
        title <- atomically (tryReadTBQueue titles)
        forM_ title $ \t -> do
          result <- if phaseName s=="Live" then trySync (update t)
                    else pure (Left (toException (userError "Not live")))
          emit (TitleResult gen (either (const False) (const True) result))
        now <- toInteger <$> getMonotonicTimeNSec
        next <- if phaseName s=="Live" && now>=nextPoll then do
          result <- trySync audience
          emit (Audience gen (either (const Nothing) id result))
          pure (now+5000000000)
          else pure nextPoll
        threadDelay 200000
        loop next
  loop 0

listenersFor :: T.Text -> Value -> Maybe Int
listenersFor mount (Object root) = do
  Object stats <- KM.lookup "icestats" root
  sources <- KM.lookup "source" stats
  let rows=case sources of Array xs -> V.toList xs; x@(Object _) -> [x]; _ -> []
      matches (Object row) = do
        String url <- KM.lookup "listenurl" row
        uri <- parseURI (T.unpack url)
        guard (T.pack (uriPath uri)==mount)
        Number n <- KM.lookup "listeners" row
        count <- toBoundedInteger n
        guard (count>=0)
        pure count
      matches _=Nothing
  case [n | row<-rows,Just n<-[matches row]] of [n] -> Just n; _ -> Nothing
listenersFor _ _=Nothing
