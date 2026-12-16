-- Exact material HTTP replay. Pure request-id join, then method/URL/body match.
-- v1 generic URL/FIFO callers remain separate; unknown legacy POST bodies never
-- become an exact-match record. No capability endpoint is logged here.
module Viewer.MaterialReplay
  ( ExactKey, ExactReply, ExactIndex, buildExactIndex, takeExactReply ) where
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Control.Monad (foldM)
import Data.Word (Word8,Word16,Word32)
type ExactKey = (Word8,BS.ByteString,BS.ByteString)
type ExactReply = (Word32,Word16,BS.ByteString,BS.ByteString)
type ExactIndex = M.Map ExactKey [ExactReply]

{-# INLINE buildExactIndex #-}
buildExactIndex :: [(Word32,Word8,BS.ByteString,BS.ByteString)]
                -> [ExactReply] -> Either String ExactIndex
buildExactIndex requests responses = do
  reqs <- foldM add M.empty requests
  _ <- foldM (\seen (rid,_,_,_)->if S.member rid seen then Left "duplicate HTTP response id"
             else Right(S.insert rid seen)) S.empty responses
  pure $ foldr (join reqs) M.empty responses
  where
    add m (rid,method,url,body)
      | M.member rid m = Left "duplicate HTTP request id"
      | otherwise = Right(M.insert rid (method,url,body) m)
    join reqs reply@(rid,_,_,_) out = case M.lookup rid reqs of
      Just key@(method,_,body)
        | method==0 && BS.null body || method==1 && not(BS.null body) ->
            M.insertWith (++) key [reply] out
      _ -> out -- orphan/other method/unobserved POST body cannot prove a match

{-# INLINE takeExactReply #-}
takeExactReply :: ExactKey -> ExactIndex -> M.Map ExactKey Int
               -> (M.Map ExactKey Int,Maybe ExactReply)
takeExactReply key index consumed =
  let i=M.findWithDefault 0 key consumed
  in case drop i (M.findWithDefault [] key index) of
       x:_ -> (M.insert key (i+1) consumed,Just x)
       [] -> (consumed,Nothing)
