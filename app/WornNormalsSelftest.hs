-- | worn-normals-hs-selftest -- [WORNNRM] (lane-LOOK 2026-12-22): the Haskell mesh loader's worn normals and tangents.
--
-- The twin of engine/tests/worn_normals_test.cpp (the text there says what is checked and why): the same files
-- (tools/make_worn_normal_fixtures.py) through 'decodeMeshAsset' + 'decodeMeshLOD' and the truth taken from the loader's
-- own positions, indices and texture coordinates. With the dump of the C++ program the two loaders are compared as well.
--
--   worn-normals-hs-selftest                             the files built in (the QC runs it in an empty folder); exit 0 = PASS
--   worn-normals-hs-selftest \<fixture dir\> [dump.bin]   the files of that folder
--   worn-normals-hs-selftest --neg-raw-copy              OPENGIRL_WORN_NORMALS=0 (the old code): must FAIL, all four files off
module Main (main) where

import           Control.Monad (forM, unless, when)
import qualified Data.ByteString as BS
import           Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import           Data.Word (Word32)
import           GHC.Float (castFloatToWord32, castWord32ToFloat, float2Double)
import           System.Environment (getArgs, setEnv)
import           System.Exit (exitFailure)
import           Text.Printf (printf)

import           Renderer.Types (SkinnedPBRVertex(..))
import           Viewer.MeshCache (DecodedMesh(..), decodeMeshLOD)
import           Viewer.MeshDecode (decodeMeshAsset)
import           WornNormalsFixtures (fixtures)

type D3 = (Double, Double, Double)

sub, cross :: D3 -> D3 -> D3
sub (a,b,c) (x,y,z) = (a-x, b-y, c-z)
cross (a,b,c) (x,y,z) = (b*z - c*y, c*x - a*z, a*y - b*x)

mul :: Double -> D3 -> D3
mul s (a,b,c) = (s*a, s*b, s*c)

dot :: D3 -> D3 -> Double
dot (a,b,c) (x,y,z) = a*x + b*y + c*z

unit :: D3 -> D3
unit v = mul (1 / sqrt (dot v v)) v

degrees :: D3 -> D3 -> Double
degrees a b = acos (max (-1) (min 1 (dot (unit a) (unit b)))) * 57.29577951308232

d3 :: (Float, Float, Float) -> D3
d3 (a,b,c) = (float2Double a, float2Double b, float2Double c)

worn :: BS.ByteString -> Maybe DecodedMesh
worn b = case decodeMeshAsset b >>= decodeMeshLOD of
  Just m | dmIsRigged m, not (VS.null (dmSkinnedVerts m)) -> Just m
  _ -> Nothing

-- | Worst angle of a normal, of a tangent, and the counts of wrong bitangents, wrong lengths, corners looked at.
against :: DecodedMesh -> (Double, Double, Int, Int, Int)
against m = (maximum ns, maximum ts, count hs, count ls, length ns)
  where
    count = length . filter id
    (ns, ts, hs, ls) = unzip4' (concatMap corner [0 .. VS.length (dmIdxs m) `div` 3 - 1])
    unzip4' xs = ([a | (a,_,_,_) <- xs], [b | (_,b,_,_) <- xs], [c | (_,_,c,_) <- xs], [d | (_,_,_,d) <- xs])
    corner t =
      let vs = [ dmSkinnedVerts m VS.! fromIntegral (dmIdxs m VS.! (3*t + k)) | k <- [0, 1, 2] ]
          pos k = d3 (spvPos (vs !! k))
          uv k = let (u, v) = spvTexCoord (vs !! k) in (float2Double u, float2Double v)
          e1 = pos 1 `sub` pos 0; e2 = pos 2 `sub` pos 0
          n = unit (cross e1 e2)
          (u0, v0) = uv 0; (u1, v1) = uv 1; (u2, v2) = uv 2
          du1 = u1 - u0; dv1 = v1 - v0; du2 = u2 - u0; dv2 = v2 - v0
          r = 1 / (du1*dv2 - du2*dv1)
          dPdu = mul r (mul dv2 e1 `sub` mul dv1 e2)
          dPdv = mul r (mul du1 e2 `sub` mul du2 e1)
      in [ ( degrees nn n, degrees tt dPdu
           , not (dot (mul (float2Double w) (cross nn tt)) dPdv < 0)          -- v grows downwards in the picture
           , not (abs (dot nn nn - 1) < 1e-5 && abs (dot tt tt - 1) < 1e-5) )
         | v <- vs, let nn = d3 (spvNormal v); (tx, ty, tz, w) = spvTangent v; tt = d3 (tx, ty, tz) ]

directions :: DecodedMesh -> [Float]
directions m = concat [ [a, b, c, x, y, z, w] | v <- VS.toList (dmSkinnedVerts m)
                                             , let (a, b, c) = spvNormal v; (x, y, z, w) = spvTangent v ]

bits :: [Float] -> [Word32]
bits = map castFloatToWord32

main :: IO ()
main = do
  args <- getArgs
  let (neg, dir, dump) = case args of
        ["--neg-raw-copy"] -> (True, Nothing, Nothing)
        (d : f : _)        -> (False, Just d, Just f)
        [d]                -> (False, Just d, Nothing)
        []                 -> (False, Nothing, Nothing)
      load name = worn <$> case dir of
        Just d  -> BS.readFile (d ++ "/" ++ name ++ ".mesh")
        Nothing -> pure (fromMaybe BS.empty (lookup name fixtures))
  when neg (setEnv "OPENGIRL_WORN_NORMALS" "0")                             -- before the first decode: read once
  truth <- forM ["turn", "stretch", "skew", "mirror"] $ \name -> do
    r <- load name
    case r of
      Nothing -> printf "FAIL %s: not decoded\n" name >> pure (False, [])
      Just m -> do
        let (an, at, hand, len, seen) = against m
            right = seen == 24 && an < 0.2 && at < 0.2 && hand == 0 && len == 0
        printf "%s %-8s normal off by at most %.3f deg, tangent %.3f deg, bitangent the wrong way %d of %d, length wrong %d\n"
               (if right then "ok  " else "OFF " :: String) name an at hand seen len
        pure (right, directions m)
  plain <- maybe [] directions <$> load "plain"
  kept <- forM ["plain", "uniform", "flat", "crushed", "nan"] $ \name -> do
    r <- load name
    let got = maybe [] directions r
        same = not (null got) && bits got == bits plain
    printf "%s %-8s normals + tangents %s\n" (if same then "ok  " else "FAIL" :: String) name
           (if same then "kept bit for bit" else "CHANGED or not decoded" :: String)
    pure (same, got)
  twin <- case dump of
    Nothing -> pure True
    Just f -> do
      other <- floats <$> BS.readFile f
      let ours = concat [ d | (_, d) <- truth ++ kept ]
          far = maximum (0 : zipWith (\a b -> abs (a - b)) ours other)
          differ = length (filter id (zipWith (/=) (bits ours) (bits other)))
          ok = length ours == length other && not (null ours) && far <= 2.0e-6
      printf "%s both loaders: %d numbers here, %d there, %d differ in a bit, largest difference %.2g\n"
             (if ok then "ok  " else "FAIL" :: String) (length ours) (length other) differ far
      pure ok
  let off = length (filter (not . fst) truth)
      bad = length (filter (not . fst) kept)
      unread = length (filter (null . snd) truth)
      pass = bad == 0 && unread == 0 && twin && off == 0
  printf "WORN-NORMALS-HS-SELFTEST %s (files off: %d of 4, kept files changed or unread: %d)\n"
         (if pass then "PASS" else "FAIL" :: String) off (bad + unread)
  unless pass exitFailure

-- | The dump of the C++ program: per file a vertex count and 7 floats a vertex.
floats :: BS.ByteString -> [Float]
floats b
  | BS.length b < 4 = []
  | otherwise = [ castWord32ToFloat (word (BS.drop (4 + 4*k) b)) | k <- [0 .. n - 1] ] ++ floats (BS.drop (4 + 4*n) b)
  where n = 7 * fromIntegral (word b) :: Int

-- | The first four bytes, little endian.
word :: BS.ByteString -> Word32
word s = sum [ fromIntegral (BS.index s k) * 256 ^ k | k <- [0 .. 3] ]
