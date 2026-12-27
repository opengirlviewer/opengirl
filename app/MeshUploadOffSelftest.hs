{-# LANGUAGE OverloadedStrings #-}
-- | The old mesh loaders and the old upload are switched off (Viewer.Mesh.Upload.meshUploadEnabled) as long as they exist:
-- the upload refuses before it opens a connection, and the loader refuses a file that is fine. (The window that called them
-- is gone since 2026-12-22; the new one has a test of its own, upload-window-selftest.)
-- NEG (--neg-gate-open): both checks with the switch forced on must FAIL.
module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))

import Viewer.Mesh.GLTFLoader (loadGLB)
import Viewer.Mesh.Types (MeshLODSet (..), MeshModel (..))
import Viewer.Mesh.Upload (UploadRequest (..), loadMeshFileIf, meshUploadEnabled, meshUploadOffText, uploadMeshIf)

main :: IO ()
main = do
  args <- getArgs
  let gate = "--neg-gate-open" `elem` args || meshUploadEnabled
      refused :: Either String a -> Bool
      refused = either (== meshUploadOffText) (const False)
  tmp <- getTemporaryDirectory
  let path = tmp </> "opengirl-mesh-upload-off.glb"
  BS.writeFile path triangleGlb
  direct <- loadGLB path
  model <- case direct of
    Right m | length (mmSubmeshes m) == 1 -> pure m
    Right _  -> failed "the test file does not hold one part"
    Left err -> failed ("the test file itself does not load: " ++ err)

  loaded <- loadMeshFileIf gate path
  -- Loopback, port 9: with the switch on this is a refused connection, never a server.
  sent <- uploadMeshIf gate "http://127.0.0.1:9/"
            (UploadRequest "selftest" "" (MeshLODSet model Nothing Nothing Nothing Nothing) Nothing)

  removeFile path

  let checks =
        [ ("switch: meshUploadEnabled is off", not meshUploadEnabled)
        , ("load: a good file is refused", refused loaded)
        , ("upload: refused before any connection", refused sent)
        ]
      bad = [ name | (name, ok) <- checks, not ok ]
  forM_ bad $ \name -> putStrLn ("MESH_UPLOAD_OFF_SELFTEST FAIL " ++ name)
  unless (null bad) exitFailure
  putStrLn "MESH_UPLOAD_OFF_SELFTEST PASS switch=off load=refused upload=refused"

failed :: String -> IO a
failed why = putStrLn ("MESH_UPLOAD_OFF_SELFTEST FAIL setup: " ++ why) >> exitFailure

-- | One triangle as a .glb: a file the loader accepts.
triangleGlb :: BS.ByteString
triangleGlb = BL.toStrict (BB.toLazyByteString (mconcat
    [ BB.word32LE 0x46546C67, BB.word32LE 2, BB.word32LE (size (28 + BS.length json + BS.length bin))
    , BB.word32LE (size (BS.length json)), BB.word32LE 0x4E4F534A, BB.byteString json
    , BB.word32LE (size (BS.length bin)),  BB.word32LE 0x004E4942, BB.byteString bin ]))
  where
    size = fromIntegral
    bin  = BL.toStrict (BB.toLazyByteString (foldMap BB.floatLE [0, 0, 0, 1, 0, 0, 0, 1, 0]))
    body = "{\"asset\":{\"version\":\"2.0\"},\"buffers\":[{\"byteLength\":36}],\
           \\"bufferViews\":[{\"buffer\":0,\"byteLength\":36}],\
           \\"accessors\":[{\"bufferView\":0,\"componentType\":5126,\"count\":3,\"type\":\"VEC3\"}],\
           \\"meshes\":[{\"primitives\":[{\"attributes\":{\"POSITION\":0}}]}]}"
    json = body <> BC.replicate ((4 - BS.length body `mod` 4) `mod` 4) ' '
