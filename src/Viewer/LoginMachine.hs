{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The machine facts the login request reports about itself: @mac@, @id0@
-- and the platform version.  Linden's public login documentation defines
-- @mac@ as the computer's MAC address and @id0@ as a hardware hash based on
-- the serial number of the first hard drive.  Both go on the wire as 32
-- lowercase hex characters (an MD5 digest), never the raw value, and never
-- zeros.  When a value cannot be read, the hash comes from the best stable
-- fact that could be read, and 'miMacSource' / 'miId0Source' say which.
--
-- Win32 is queried through plain FFI from Haskell (kernel32 is always
-- linked; @iphlpapi@ and @ntdll@ are resolved at run time, so the link line
-- does not change).
module Viewer.LoginMachine
  ( MachineIdentity(..)
  , AdapterCandidate(..)
  , loginIdHash
  , isLoginIdHash
  , renderMacAddress
  , choosePrimaryAdapter
  , windowsProductName
  , renderPlatformString
  , renderPlatformVersion
  , fallbackMachineIdentity
  , probeMachineIdentity
  , describeMachineIdentity
  ) where

import Control.Exception (SomeException, try, evaluate)
import Data.Char (isHexDigit, isLower, isDigit, isSpace, toLower, toUpper)
import Data.List (isInfixOf)
import Data.Maybe (listToMaybe)
import Data.Word (Word8, Word32)
import Numeric (showHex)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Digest.Pure.MD5 as MD5
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Environment (lookupEnv)

#if defined(mingw32_HOST_OS)
import Control.Exception (bracket)

import Data.Bits ((.|.))
import Foreign
  ( FunPtr, Ptr, allocaBytes, castFunPtr, castFunPtrToPtr, nullFunPtr, nullPtr
  , peekByteOff, pokeByteOff, peekArray, plusPtr, with, fillBytes )
import Foreign.C.String (CString, CWString, peekCString, withCString, withCWString)
import Foreign.C.Types (CInt(..), CULong(..))
#else
import Data.List (sort)
import System.Directory (listDirectory)
#endif

-- | What the login request says about this machine.  Only hashes and
-- non-secret source labels live here, never the raw MAC or serial.
data MachineIdentity = MachineIdentity
  { miMacHash :: !String          -- ^ 32 lowercase hex characters
  , miMacSource :: !String        -- ^ which fact was hashed, for the log
  , miId0Hash :: !String          -- ^ 32 lowercase hex characters
  , miId0Source :: !String        -- ^ which fact was hashed, for the log
  , miPlatform :: !String         -- ^ "Win" or "Lnx"
  , miPlatformVersion :: !String  -- ^ e.g. "10.0.26200"
  , miPlatformString :: !String   -- ^ e.g. "Microsoft Windows 11 (Build 26200)"
  } deriving (Eq, Show)

-- | One network adapter, as the MAC choice needs to see it.
data AdapterCandidate = AdapterCandidate
  { acType :: !Word32        -- ^ IANA ifType: 6 = Ethernet, 71 = IEEE 802.11
  , acDescription :: !String
  , acAddress :: ![Word8]
  } deriving (Eq, Show)

-- | MD5 of the UTF-8 bytes, as 32 lowercase hex characters.  The digest of
-- any input is all zeros with probability 2^-128.  If it happens, the input
-- is hashed again with a marker, so "never zeros" holds for every input,
-- not just in practice.
loginIdHash :: String -> String
loginIdHash input =
  let digestOf value = show (MD5.md5 (LBS.fromStrict (TE.encodeUtf8 (T.pack value))))
      first = digestOf input
  in if all (== '0') first then digestOf ('#' : input) else first

-- | The wire shape: exactly 32 lowercase hex characters, not all zeros.
isLoginIdHash :: String -> Bool
isLoginIdHash value =
  length value == 32
    && all (\c -> isHexDigit c && (isDigit c || isLower c)) value
    && any (/= '0') value

-- | "00:1A:2B:3C:4D:5E", the text that is hashed for @mac@.
renderMacAddress :: [Word8] -> String
renderMacAddress bytes =
  let hexByte b = let s = map toUpper (showHex b "") in if length s == 1 then '0' : s else s
      joinColons [] = []
      joinColons [x] = x
      joinColons (x:xs) = x ++ ":" ++ joinColons xs
  in joinColons (map hexByte bytes)

-- | The primary adapter: a 6-byte, non-zero address.  The first choice is a
-- physical Ethernet or Wi-Fi adapter with a factory (universally
-- administered) address.  If there is none, take the first usable address
-- in the OS order.
choosePrimaryAdapter :: [AdapterCandidate] -> Maybe AdapterCandidate
choosePrimaryAdapter candidates =
  listToMaybe (filter preferred usable ++ usable)
  where
    usable = filter usableAddress candidates
    usableAddress c = length (acAddress c) == 6 && any (/= 0) (acAddress c)
    preferred c = acType c `elem` [6, 71]
      && not (locallyAdministered c)
      && not (virtualDescription (acDescription c))
    locallyAdministered c = case acAddress c of
      (b:_) -> odd (b `div` 2)   -- bit 1 of the first octet
      [] -> True
    virtualDescription description =
      let lowered = map toLower description
      in any (`isInfixOf` lowered)
           [ "virtual", "hyper-v", "vpn", "tap-", "loopback", "bluetooth"
           , "vmware", "virtualbox", "wsl", "npcap", "tunnel", "wan miniport" ]

-- | Windows marketing name from the kernel version.  Windows 11 still reports
-- 10.0; its build numbers start at 22000.
windowsProductName :: Word32 -> Word32 -> Word32 -> String
windowsProductName major minor build = case (major, minor) of
  (10, 0) | build >= 22000 -> "Windows 11"
          | otherwise -> "Windows 10"
  (6, 3) -> "Windows 8.1"
  (6, 2) -> "Windows 8"
  (6, 1) -> "Windows 7"
  _ -> "Windows NT " ++ show major ++ "." ++ show minor

renderPlatformString :: Word32 -> Word32 -> Word32 -> String
renderPlatformString major minor build =
  "Microsoft " ++ windowsProductName major minor build
    ++ " (Build " ++ show build ++ ")"

renderPlatformVersion :: Word32 -> Word32 -> Word32 -> String
renderPlatformVersion major minor build =
  show major ++ "." ++ show minor ++ "." ++ show build

-- | Used only if the probe itself throws.  The computer name is the stable
-- fact left.  Still hashed, still never zeros.
fallbackMachineIdentity :: String -> MachineIdentity
fallbackMachineIdentity computerName = MachineIdentity
  { miMacHash = loginIdHash ("mac:" ++ computerName)
  , miMacSource = "fallback:computer-name (probe failed)"
  , miId0Hash = loginIdHash ("id0:" ++ computerName)
  , miId0Source = "fallback:computer-name (probe failed)"
#if defined(mingw32_HOST_OS)
  , miPlatform = "Win"
  , miPlatformVersion = "unknown"
  , miPlatformString = "Microsoft Windows (version unreadable)"
#else
  , miPlatform = "Lnx"
  , miPlatformVersion = "unknown"
  , miPlatformString = "Linux (version unreadable)"
#endif
  }

-- | One log line.  Hashes are cut to their first 6 characters, and the raw
-- MAC and serial never reach the log.
describeMachineIdentity :: MachineIdentity -> String
describeMachineIdentity identity =
  "[Login] machine mac=" ++ take 6 (miMacHash identity) ++ "..(32hex)"
    ++ " mac_source=" ++ miMacSource identity
    ++ " id0=" ++ take 6 (miId0Hash identity) ++ "..(32hex)"
    ++ " id0_source=" ++ miId0Source identity
    ++ " platform=" ++ miPlatform identity
    ++ " platform_version=" ++ miPlatformVersion identity
    ++ " platform_string=\"" ++ miPlatformString identity ++ "\""

-- | Read this machine's facts.  It never throws.  Every missing value falls
-- back to a stable hash of what could be read.
probeMachineIdentity :: IO MachineIdentity
probeMachineIdentity = do
  computerName <- readComputerName
  probed <- try (probeWith computerName) :: IO (Either SomeException MachineIdentity)
  case probed of
    Right identity -> pure identity
    Left _ -> pure (fallbackMachineIdentity computerName)

probeWith :: String -> IO MachineIdentity
probeWith computerName = do
  adapters <- safely [] readAdapters
  diskSerial <- safely Nothing readFirstDiskSerial
  volumeSerial <- safely Nothing readSystemVolumeSerial
  (platform, platformVersion, platformString) <- safely
    (defaultPlatform, "unknown", defaultPlatformString) readPlatform
  let primary = choosePrimaryAdapter adapters
      macText = fmap (renderMacAddress . acAddress) primary
      (id0Input, id0Source) = case (diskSerial, volumeSerial, macText) of
        (Just serial, _, _) -> (serial, "disk0-serial")
        (Nothing, Just serial, _) -> (serial, "fallback:system-volume-serial (disk0 serial unreadable)")
        (Nothing, Nothing, Just mac) -> ("id0:" ++ mac, "fallback:mac (no disk or volume serial)")
        (Nothing, Nothing, Nothing) -> ("id0:" ++ computerName, "fallback:computer-name (no disk, volume or mac)")
      (macInput, macSource) = case primary of
        Just adapter -> (renderMacAddress (acAddress adapter),
                         "adapter:" ++ adapterTypeName (acType adapter)
                           ++ " (" ++ show (length adapters) ++ " seen)")
        Nothing -> ("mac:" ++ id0Input,
                    "fallback:id0-input (no usable adapter address, "
                      ++ show (length adapters) ++ " seen)")
  evaluate MachineIdentity
    { miMacHash = loginIdHash macInput
    , miMacSource = macSource
    , miId0Hash = loginIdHash id0Input
    , miId0Source = id0Source
    , miPlatform = platform
    , miPlatformVersion = platformVersion
    , miPlatformString = platformString
    }

adapterTypeName :: Word32 -> String
adapterTypeName 6 = "ethernet"
adapterTypeName 71 = "wifi"
adapterTypeName other = "iftype-" ++ show other

safely :: forall a. a -> IO a -> IO a
safely fallback action = do
  result <- try (action >>= evaluate) :: IO (Either SomeException a)
  pure (either (const fallback) id result)

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

readComputerName :: IO String
readComputerName = do
  names <- mapM lookupEnv ["COMPUTERNAME", "HOSTNAME"]
  case [trim n | Just n <- names, not (null (trim n))] of
    (name:_) -> pure name
    [] -> pure "opengirl-unnamed-machine"

#if defined(mingw32_HOST_OS)

defaultPlatform :: String
defaultPlatform = "Win"

defaultPlatformString :: String
defaultPlatformString = "Microsoft Windows (version unreadable)"

-- kernel32 (always linked)
foreign import ccall unsafe "GetModuleHandleW"
  c_GetModuleHandleW :: CWString -> IO (Ptr ())
foreign import ccall unsafe "LoadLibraryW"
  c_LoadLibraryW :: CWString -> IO (Ptr ())
foreign import ccall unsafe "GetProcAddress"
  c_GetProcAddress :: Ptr () -> CString -> IO (FunPtr ())
foreign import ccall unsafe "CreateFileW"
  c_CreateFileW :: CWString -> Word32 -> Word32 -> Ptr () -> Word32 -> Word32
                -> Ptr () -> IO (Ptr ())
foreign import ccall unsafe "DeviceIoControl"
  c_DeviceIoControl :: Ptr () -> Word32 -> Ptr () -> Word32 -> Ptr () -> Word32
                    -> Ptr Word32 -> Ptr () -> IO CInt
foreign import ccall unsafe "CloseHandle"
  c_CloseHandle :: Ptr () -> IO CInt
foreign import ccall unsafe "GetVolumeInformationW"
  c_GetVolumeInformationW :: CWString -> CWString -> Word32 -> Ptr Word32
                          -> Ptr Word32 -> Ptr Word32 -> CWString -> Word32
                          -> IO CInt

-- Resolved at run time from iphlpapi.dll / ntdll.dll.
type GetAdaptersInfoFn = Ptr () -> Ptr CULong -> IO CULong
foreign import ccall "dynamic"
  mkGetAdaptersInfo :: FunPtr GetAdaptersInfoFn -> GetAdaptersInfoFn

type RtlGetVersionFn = Ptr () -> IO CInt
foreign import ccall "dynamic"
  mkRtlGetVersion :: FunPtr RtlGetVersionFn -> RtlGetVersionFn

lookupProc :: Bool -> String -> String -> IO (Maybe (FunPtr ()))
lookupProc load moduleName procName = do
  hModule <- withCWString moduleName $ \name ->
    if load then c_LoadLibraryW name else c_GetModuleHandleW name
  if hModule == nullPtr
    then pure Nothing
    else do
      proc' <- withCString procName (c_GetProcAddress hModule)
      pure (if castFunPtrToPtr proc' == nullPtr || proc' == nullFunPtr
              then Nothing else Just proc')

-- | IP_ADAPTER_INFO (x64): Next @0, Description @272 (char[132]),
-- AddressLength @404, Address @408 (BYTE[8]), Type @420.
readAdapters :: IO [AdapterCandidate]
readAdapters = do
  found <- lookupProc True "iphlpapi.dll" "GetAdaptersInfo"
  case found of
    Nothing -> pure []
    Just procPtr -> do
      let getAdaptersInfo = mkGetAdaptersInfo (castFunPtr' procPtr)
      needed <- with (0 :: CULong) $ \sizePtr -> do
        _ <- getAdaptersInfo nullPtr sizePtr
        peekByteOff sizePtr 0 :: IO CULong
      if needed == 0 || needed > 1024 * 1024
        then pure []
        else allocaBytes (fromIntegral needed) $ \buffer ->
          with needed $ \sizePtr -> do
            status <- getAdaptersInfo buffer sizePtr
            if status /= 0 then pure [] else walk buffer (64 :: Int)
  where
    castFunPtr' :: FunPtr () -> FunPtr GetAdaptersInfoFn
    castFunPtr' = castFunPtr
    walk node budget
      | node == nullPtr || budget <= 0 = pure []
      | otherwise = do
          next <- peekByteOff node 0 :: IO (Ptr ())
          description <- peekCString (node `plusPtr` 272)
          addressLength <- peekByteOff node 404 :: IO Word32
          address <- peekArray (fromIntegral (min 8 addressLength)) (node `plusPtr` 408)
          adapterType <- peekByteOff node 420 :: IO Word32
          rest <- walk next (budget - 1)
          pure (AdapterCandidate adapterType description address : rest)

-- | STORAGE_DEVICE_DESCRIPTOR.SerialNumberOffset of \\.\PhysicalDrive0,
-- opened with no access rights (a query needs none, so no admin).
readFirstDiskSerial :: IO (Maybe String)
readFirstDiskSerial =
  withCWString "\\\\.\\PhysicalDrive0" $ \path -> do
    let fileShareReadWrite = 1 .|. 2
        openExisting = 3
        invalidHandle = nullPtr `plusPtr` (-1)
    bracket (c_CreateFileW path 0 fileShareReadWrite nullPtr openExisting 0 nullPtr)
            (\handle -> if handle == invalidHandle || handle == nullPtr
                          then pure 0 else c_CloseHandle handle)
            $ \handle ->
      if handle == invalidHandle || handle == nullPtr
        then pure Nothing
        else allocaBytes 12 $ \query -> allocaBytes 4096 $ \out ->
          with (0 :: Word32) $ \returned -> do
            fillBytes query 0 12   -- StorageDeviceProperty, PropertyStandardQuery
            fillBytes out 0 4096
            ok <- c_DeviceIoControl handle 0x002D1400 query 12 out 4096 returned nullPtr
            got <- peekByteOff returned 0 :: IO Word32
            serialOffset <- peekByteOff out 24 :: IO Word32
            if ok == 0 || serialOffset == 0 || serialOffset >= got || got > 4096
              then pure Nothing
              else do
                serial <- trim <$> peekCString (out `plusPtr` fromIntegral serialOffset)
                pure (if null serial || all (\c -> c == '0' || c == '.') serial
                        then Nothing else Just serial)

readSystemVolumeSerial :: IO (Maybe String)
readSystemVolumeSerial = do
  drive <- maybe "C:" id <$> lookupEnv "SystemDrive"
  withCWString (drive ++ "\\") $ \root ->
    with (0 :: Word32) $ \serialPtr -> do
      ok <- c_GetVolumeInformationW root nullPtr 0 serialPtr nullPtr nullPtr nullPtr 0
      serial <- peekByteOff serialPtr 0 :: IO Word32
      pure (if ok == 0 || serial == 0
              then Nothing
              else Just ("volume:" ++ map toUpper (showHex serial "")))

-- | RTL_OSVERSIONINFOW: size @0 (= 276), major @4, minor @8, build @12.
readPlatform :: IO (String, String, String)
readPlatform = do
  found <- lookupProc False "ntdll.dll" "RtlGetVersion"
  case found of
    Nothing -> pure (defaultPlatform, "unknown", defaultPlatformString)
    Just procPtr -> allocaBytes 276 $ \info -> do
      fillBytes info 0 276
      pokeByteOff info 0 (276 :: Word32)
      status <- mkRtlGetVersion (castFunPtr procPtr) info
      if status /= 0
        then pure (defaultPlatform, "unknown", defaultPlatformString)
        else do
          major <- peekByteOff info 4 :: IO Word32
          minor <- peekByteOff info 8 :: IO Word32
          build <- peekByteOff info 12 :: IO Word32
          pure ( defaultPlatform
               , renderPlatformVersion major minor build
               , renderPlatformString major minor build )

#else

defaultPlatform :: String
defaultPlatform = "Lnx"

defaultPlatformString :: String
defaultPlatformString = "Linux (version unreadable)"

readAdapters :: IO [AdapterCandidate]
readAdapters = do
  names <- sort . filter (/= "lo") <$> listDirectory "/sys/class/net"
  fmap concat $ mapM readOne names
  where
    readOne name = do
      raw <- safely "" (readFile ("/sys/class/net/" ++ name ++ "/address"))
      let octets = parseOctets (trim raw)
      pure [AdapterCandidate 6 name octets | length octets == 6]
    parseOctets text = case words (map (\c -> if c == ':' then ' ' else c) text) of
      parts | all (\p -> length p == 2 && all isHexDigit p) parts ->
        map (fromIntegral . (read :: String -> Int) . ("0x" ++)) parts
      _ -> []

readFirstDiskSerial :: IO (Maybe String)
readFirstDiskSerial = pure Nothing

readSystemVolumeSerial :: IO (Maybe String)
readSystemVolumeSerial = do
  raw <- safely "" (readFile "/etc/machine-id")
  pure (if null (trim raw) then Nothing else Just ("machine-id:" ++ trim raw))

readPlatform :: IO (String, String, String)
readPlatform = do
  release <- trim <$> safely "" (readFile "/proc/sys/kernel/osrelease")
  pure (defaultPlatform, if null release then "unknown" else release,
        "Linux " ++ release)

#endif
