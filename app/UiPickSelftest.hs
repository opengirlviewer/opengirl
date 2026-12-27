{-# LANGUAGE OverloadedStrings #-}
module Main where
import qualified OpenGirl.Env
import Control.Monad (unless)
import Data.IORef
import qualified Data.Sequence as Seq
import qualified Data.ByteString as BS
import System.Exit (exitFailure)
import Viewer.GUI.PeopleSearch
import Viewer.LoginMenu
import Viewer.LoginProfiles
import Viewer.LaunchDisposition
import Viewer.UITypes
check label ok = unless ok (putStrLn ("FAIL " ++ label) >> exitFailure)
main = do
 OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
 let r=cmdToRaw (ListRow 31100 "Aurora" True)
 check "selected fullwidth wire variant" (crType r==uiButton && crId r==31100 && crF r==(4,0,0,1))
 check "unselected wire state" (crF (cmdToRaw (ListRow 31101 "Aurora" False))==(4,0,0,0))
 check "list row wire variant" (let b=cmdToRaw (ButtonRow 31102 "Aurora") in crType b==uiButton && crId b==31102 && crF b==(6,0,0,0))
 check "ordinary Button wire unchanged" (crF (cmdToRaw (Button 7 "x"))==(0,0,0,0))
 check "compact Button wire unchanged" (crF (cmdToRaw (ButtonCompact 7 "x"))==(1,0,0,0))
 check "wrap Button wire unchanged" (crF (cmdToRaw (ButtonWrap 7 "x"))==(0,0,0,1))
 check "UTF8 row labels retain budget" (BS.length (crText (cmdToRaw (ListRow 1 "Aurora" True)))<=127)
 let menu=renderPreSession (Right InteractiveMenu) (initialLoginMenuModel 1440 810 0 (Right emptyProfileStore) (Left (CredentialLegacyNotFound [])) [])
     fullSpan (DrawRectFilled _ _ w h _ _ _) = (w>=1439 && h<=8) || (h>=809 && w<=8)
     fullSpan (DrawLine x0 y0 x1 y1 _ _ _) = (abs (x1-x0)>=1439 && abs (y1-y0)<=1) || (abs (y1-y0)>=809 && abs (x1-x0)<=1)
     fullSpan _ = False
 check "ordinary login command stream has no viewport-spanning stripe on either axis" (not (any fullSpan menu))
 putStrLn "PASS ui-pick legacy button wire and ordinary login stripe contract (People controller tested separately)"
