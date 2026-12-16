{-# LANGUAGE OverloadedStrings #-}
-- | People directory wire payloads. Own protocol data only; no viewer/GUI IO.
module Viewer.PeopleProtocol
 ( PeopleSearchResult(..), PeopleReply(..)
 , validatePeopleQuery, encodePeopleQueryBytes, decodePeopleReply
 ) where
import Data.Char (isControl)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import LLCommon.UUID (LLUUID(..),uuidToString)

data PeopleSearchResult=PeopleSearchResult
 { psrAgentID :: !Text,psrFirstName :: !Text,psrLastName :: !Text,psrOnline :: !Bool
 } deriving(Eq,Show)
data PeopleReply=PeopleReply
 { prAgentID :: !LLUUID,prQueryID :: !LLUUID,prPeople :: ![PeopleSearchResult] } deriving(Eq,Show)

{-# INLINE validatePeopleQuery #-}
validatePeopleQuery :: Text -> Either Text Text
validatePeopleQuery raw
 | T.null query=Left "Enter a name to search."
 | T.any isControl query=Left "A search name cannot contain control characters."
 | BS.length(TE.encodeUtf8 query)>254=Left "The search name is too long (maximum 254 UTF-8 bytes)."
 | otherwise=Right query
 where query=T.strip raw

{-# INLINE encodePeopleQueryBytes #-}
encodePeopleQueryBytes :: Text -> Either Text ByteString
encodePeopleQueryBytes raw=(\q -> BS.snoc(TE.encodeUtf8 q) 0) <$> validatePeopleQuery raw

-- DirPeopleReply Low36: AgentID16 + QueryID16 + block count1;
-- each block has AgentID16, first/last/group Var1, online1, reputation4.
{-# INLINE decodePeopleReply #-}
decodePeopleReply :: ByteString -> Either Text PeopleReply
decodePeopleReply bytes
 | total<33=Left "DirPeopleReply header is truncated."
 | otherwise=do
   (rows,end)<-records (fromIntegral(BS.index bytes 32)) 33 []
   if end/=total then Left "DirPeopleReply has trailing or malformed data." else
    Right(PeopleReply(LLUUID(BS.take 16 bytes))(LLUUID(BS.take 16(BS.drop 16 bytes))) rows)
 where
  total=BS.length bytes
  var1 offset
   | offset>=total=Left "DirPeopleReply string length is missing."
   | otherwise=
      let n=fromIntegral(BS.index bytes offset);end=offset+1+n
      in if end>total then Left "DirPeopleReply string is truncated."
         else Right(BS.take n(BS.drop(offset+1) bytes),end)
  text raw=
   let value=if not(BS.null raw)&&BS.last raw==0 then BS.init raw else raw
   in if BS.elem 0 value then Left "DirPeopleReply name contains an embedded null."
      else case TE.decodeUtf8' value of
       Left _ -> Left "DirPeopleReply name is not valid UTF-8."
       Right value' -> Right value'
  records 0 offset acc=Right(reverse acc,offset)
  records n offset acc
   | offset+16>total=Left "DirPeopleReply resident UUID is truncated."
   | otherwise=do
     (first,afterFirst)<-var1(offset+16)
     (lastName,afterLast)<-var1 afterFirst
     (_,tailAt)<-var1 afterLast
     if tailAt+5>total then Left "DirPeopleReply status/reputation is truncated." else do
      firstText<-text first
      lastText<-text lastName
      let uid=T.pack(uuidToString(LLUUID(BS.take 16(BS.drop offset bytes))))
          row=PeopleSearchResult uid firstText lastText (BS.index bytes tailAt/=0)
      records(n-1)(tailAt+5)(row:acc)
