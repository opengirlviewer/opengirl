-- | QuickCheck properties for LLFilesystem modules.
module LLFilesystem.Properties
  ( llfilesystemProperties
  ) where

import Test.QuickCheck
import QCReplay (qcReplay)
import Data.Word (Word64)

import LLCommon.UUID (nullUUID)
import LLCommon.AssetType (pattern AT_NONE)

import LLFilesystem.Dir
import LLFilesystem.FileSystem
import LLFilesystem.DiskCache
import LLFilesystem.DirIterator
import LLFilesystem.DirGuard
import LLFilesystem.LFSThread

-- | Run all llfilesystem property tests.
llfilesystemProperties :: IO Bool
llfilesystemProperties = do
  let qc name prop = do
        putStrLn $ "  " ++ name ++ "..."
        qcReplay name prop
  results <- sequence
    [ -- Dir
      qc "dir_path_enum_sparse"       (property prop_path_enum_sparse)
    , qc "dir_skin_constraint_enum"   (property prop_skin_constraint_enum)
    , qc "dir_default_delimiter"      (property prop_default_delimiter)
    , qc "dir_get_base_filename"      (property prop_get_base_filename)
    , qc "dir_get_base_strip_ext"     (property prop_get_base_strip_ext)
    , qc "dir_get_dirname"            (property prop_get_dirname)
    , qc "dir_get_extension"          (property prop_get_extension)
    , qc "dir_append_path"            (property prop_append_path)
    , qc "dir_scrubbed_filename"      (property prop_scrubbed_filename)
    , qc "dir_forbidden_chars"        (property prop_forbidden_chars)
    , qc "dir_expanded_none"          (property prop_expanded_none)
    , qc "dir_xui_constant"           (property prop_xui_constant)
      -- FileSystem
    , qc "fs_mode_flags"              (property prop_fs_mode_flags)
    , qc "fs_read_write_compose"      prop_fs_read_write_compose
    , qc "fs_seek_tell"               prop_fs_seek_tell
      -- DiskCache
    , qc "dc_default_watermarks"      (property prop_dc_default_watermarks)
    , qc "dc_set_max_size"            prop_dc_set_max_size
    , qc "dc_set_high_water"          (property prop_dc_set_high_water)
    , qc "dc_set_low_water"           (property prop_dc_set_low_water)
    , qc "dc_should_purge"            (property prop_dc_should_purge)
    , qc "dc_purge_target"            (property prop_dc_purge_target)
    , qc "dc_metadata_filepath"       (property prop_dc_metadata_filepath)
      -- DirIterator
    , qc "glob_star_match"            (property prop_glob_star_match)
    , qc "glob_question_match"        (property prop_glob_question_match)
    , qc "glob_exact_match"           (property prop_glob_exact_match)
    , qc "glob_bracket_match"         (property prop_glob_bracket_match)
    , qc "glob_alternatives"          (property prop_glob_alternatives)
      -- DirGuard
    , qc "dg_unchanged"               (property prop_dg_unchanged)
    , qc "dg_changed"                 (property prop_dg_changed)
      -- LFSThread
    , qc "lfs_operation_enum"         (property prop_lfs_operation_enum)
    , qc "lfs_request_state_enum"     (property prop_lfs_request_state_enum)
    , qc "lfs_new_request"            (property prop_lfs_new_request)
    ]
  let numTotal = length results
      numPassed = length (filter id results)
  putStrLn $ "  LLFilesystem: " ++ show numPassed ++ "/" ++ show numTotal ++ " passed"
  return (and results)

-- Dir properties

prop_path_enum_sparse :: Bool
prop_path_enum_sparse =
  let ELLPath v1 = LL_PATH_PER_ACCOUNT_CHAT_LOGS  -- 12
      ELLPath v2 = LL_PATH_USER_SKIN               -- 14
  in v2 - v1 == 2  -- gap at 13

prop_skin_constraint_enum :: Bool
prop_skin_constraint_enum =
  [minBound .. maxBound] == [CURRENT_SKIN, ALL_SKINS]

prop_default_delimiter :: Bool
prop_default_delimiter =
  ldDirDelimiter defaultDir == "\\"

prop_get_base_filename :: Bool
prop_get_base_filename =
  getBaseFileName "C:\\path\\to\\file.txt" False == "file.txt"

prop_get_base_strip_ext :: Bool
prop_get_base_strip_ext =
  getBaseFileName "C:\\path\\to\\file.txt" True == "file"

prop_get_dirname :: Bool
prop_get_dirname =
  getDirName "C:\\path\\to\\file.txt" == "C:\\path\\to"

prop_get_extension :: Bool
prop_get_extension =
  getExtension "image.PNG" == "png"

prop_append_path :: Bool
prop_append_path =
  appendPath "C:\\dir" "file" == "C:\\dir\\file" &&
  appendPath "C:\\dir\\" "file" == "C:\\dir\\file" &&
  appendPath "" "file" == "file" &&
  appendPath "dir" "" == "dir"

prop_scrubbed_filename :: Bool
prop_scrubbed_filename =
  getScrubbedFileName "file:name?.txt" == "file_name_.txt"

prop_forbidden_chars :: Bool
prop_forbidden_chars =
  length getForbiddenFileChars == 9

prop_expanded_none :: Bool
prop_expanded_none =
  getExpandedFilename defaultDir LL_PATH_NONE [] == ""

prop_xui_constant :: Bool
prop_xui_constant =
  DIR_XUI == "xui" && DIR_TEXTURES == "textures" && DIR_SKINBASE == "default"

-- FileSystem properties

prop_fs_mode_flags :: Bool
prop_fs_mode_flags =
  FS_READ == 1 && FS_WRITE == 2 && FS_READ_WRITE == 3 && FS_APPEND == 6

prop_fs_read_write_compose :: Property
prop_fs_read_write_compose = ioProperty $ do
  fs <- newFileSystem nullUUID AT_NONE FS_READ_WRITE
  _ <- fsWrite fs mempty
  pos <- fsTell fs
  return (pos == 0)

prop_fs_seek_tell :: Property
prop_fs_seek_tell = ioProperty $ do
  fs <- newFileSystem nullUUID AT_NONE FS_READ
  _ <- fsSeek fs 42
  pos <- fsTell fs
  return (pos == 42)

-- DiskCache properties

prop_dc_default_watermarks :: Bool
prop_dc_default_watermarks =
  let dc = newDiskCache "C:\\cache" 1000000 False
  in dcHighPercent dc == 95.0 && dcLowPercent dc == 70.0

prop_dc_set_max_size :: Property
prop_dc_set_max_size = forAll (arbitrary :: Gen Word64) $ \sz ->
  let dc = dcSetMaxSizeBytes (newDiskCache "" 0 False) sz
  in dcMaxSizeBytes dc == sz

prop_dc_set_high_water :: Bool
prop_dc_set_high_water =
  let dc = dcSetHighWaterPercentage (newDiskCache "" 1000 False) 80.0
  in dcHighPercent dc == 80.0

prop_dc_set_low_water :: Bool
prop_dc_set_low_water =
  let dc = dcSetLowWaterPercentage (newDiskCache "" 1000 False) 50.0
  in dcLowPercent dc == 50.0

prop_dc_should_purge :: Bool
prop_dc_should_purge =
  let dc = newDiskCache "" 1000 False
  in dcShouldPurge dc 960
  && not (dcShouldPurge dc 940)

prop_dc_purge_target :: Bool
prop_dc_purge_target =
  let dc = newDiskCache "" 1000 False
  in dcPurgeTarget dc == 700

prop_dc_metadata_filepath :: Bool
prop_dc_metadata_filepath =
  let path = metaDataToFilepath "C:\\cache" nullUUID AT_NONE
  in not (null path)

-- DirIterator properties

prop_glob_star_match :: Bool
prop_glob_star_match =
  globMatch "*.txt" "hello.txt" &&
  globMatch "*" "anything" &&
  not (globMatch "*.txt" "hello.png")

prop_glob_question_match :: Bool
prop_glob_question_match =
  globMatch "?.txt" "a.txt" &&
  not (globMatch "?.txt" "ab.txt")

prop_glob_exact_match :: Bool
prop_glob_exact_match =
  globMatch "hello" "hello" &&
  not (globMatch "hello" "world")

prop_glob_bracket_match :: Bool
prop_glob_bracket_match =
  globMatch "[abc].txt" "a.txt" &&
  globMatch "[a-z].txt" "m.txt" &&
  not (globMatch "[abc].txt" "d.txt")

prop_glob_alternatives :: Bool
prop_glob_alternatives =
  globMatch "{hello,world}.txt" "hello.txt" &&
  globMatch "{hello,world}.txt" "world.txt" &&
  not (globMatch "{hello,world}.txt" "other.txt")

-- DirGuard properties

prop_dg_unchanged :: Bool
prop_dg_unchanged =
  let guard = newDirGuard "C:\\original"
  in dgCheck guard "C:\\original" == Nothing

prop_dg_changed :: Bool
prop_dg_changed =
  let guard = newDirGuard "C:\\original"
  in dgCheck guard "C:\\different" == Just "C:\\different"

-- LFSThread properties

prop_lfs_operation_enum :: Bool
prop_lfs_operation_enum =
  [minBound .. maxBound] == [FILE_READ, FILE_WRITE, FILE_RENAME, FILE_REMOVE]

prop_lfs_request_state_enum :: Bool
prop_lfs_request_state_enum =
  [minBound .. maxBound] == [LFS_PENDING, LFS_RUNNING, LFS_COMPLETE, LFS_FAILED]

prop_lfs_new_request :: Bool
prop_lfs_new_request =
  let req = newLFSRequest 42 FILE_READ "test.dat" 0 1024
  in lfsHandle req == 42
  && lfsOperation req == FILE_READ
  && lfsFilename req == "test.dat"
  && lfsOffset req == 0
  && lfsBytes req == 1024
  && lfsBytesRead req == 0
  && lfsState req == LFS_PENDING
