# tools/suite_config.ps1 -- loader for the test-tool suite's ONE config file. PURE ASCII.
#
# Dot-source it, then ask for values:
#     . (Join-Path $PSScriptRoot 'suite_config.ps1')
#     $repo = Get-SuiteValue 'BG_REPO_ROOT'
#
# Lookup order for every key, highest first:
#   1. an environment variable of the same name (non-empty)
#   2. the config file: $env:BG_SUITE_CONFIG if set, else tools\suite_config.local.env
#   3. the built-in default below (script-relative or auto-detected; never a fixed
#      machine path)
# Copy tools\suite_config.template.env to tools\suite_config.local.env to start.
# The .local.env file is git-ignored. See tools\SUITE.md.

$script:SuiteToolsDir = $PSScriptRoot

function Read-SuiteConfigFile {
  $path = $env:BG_SUITE_CONFIG
  if (-not $path) { $path = Join-Path $script:SuiteToolsDir 'suite_config.local.env' }
  $h = @{}
  if (Test-Path -LiteralPath $path) {
    foreach ($line in Get-Content -LiteralPath $path) {
      $t = $line.Trim()
      if ($t -eq '' -or $t.StartsWith('#')) { continue }
      $i = $t.IndexOf('=')
      if ($i -lt 1) { continue }
      $k = $t.Substring(0, $i).Trim(); $v = $t.Substring($i + 1).Trim()
      if ($v -ne '') { $h[$k] = $v }
    }
  }
  return $h
}

function Find-GhcMingwBin {
  $ghc = Get-Command ghc -ErrorAction SilentlyContinue
  if (-not $ghc) { return '' }
  try { $lib = (& $ghc.Source --print-libdir 2>$null | Select-Object -First 1) } catch { return '' }
  if (-not $lib) { return '' }
  # ghc's libdir is <ghc>\lib (or <ghc>\lib\lib on newer layouts); mingw sits beside lib
  foreach ($up in @('..\mingw\bin', '..\..\mingw\bin')) {
    $p = Join-Path $lib.Trim() $up
    if (Test-Path -LiteralPath $p) { return (Resolve-Path -LiteralPath $p).Path }
  }
  return ''
}

function Find-GitMingwBin {
  $git = Get-Command git -ErrorAction SilentlyContinue
  if (-not $git) { return '' }
  # git.exe sits in <git>\cmd or <git>\bin (or <git>\mingw64\bin); mingw64\bin is under <git>
  $d = Split-Path -Parent $git.Source
  foreach ($up in @('..\mingw64\bin', '.', '..\..\mingw64\bin')) {
    $p = Join-Path $d $up
    if (Test-Path -LiteralPath (Join-Path $p 'libstdc++-6.dll')) { return (Resolve-Path -LiteralPath $p).Path }
  }
  return ''
}

function Get-SuiteValue([string]$Key) {
  $ev = [Environment]::GetEnvironmentVariable($Key)
  if ($ev) { return $ev }
  if (-not $script:SuiteConfigCache) { $script:SuiteConfigCache = Read-SuiteConfigFile }
  if ($script:SuiteConfigCache.ContainsKey($Key)) { return $script:SuiteConfigCache[$Key] }
  switch ($Key) {
    'BG_REPO_ROOT'        { return (Resolve-Path -LiteralPath (Join-Path $script:SuiteToolsDir '..')).Path }
    'BG_VIEWER_BUILD_DIR' { return (Join-Path (Get-SuiteValue 'BG_REPO_ROOT') 'dist-newstyle\build\x86_64-windows\ghc-9.12.2\opengirlH-0.2.0.0\x\opengirl\build\opengirl') }
    'BG_REPLAY_CAPTURE'   { return (Join-Path (Get-SuiteValue 'BG_REPO_ROOT') 'captures\TestVenue_busy_20260614.nrpcap') }
    'BG_GHC_MINGW_BIN'    { return (Find-GhcMingwBin) }
    'BG_GIT_MINGW_BIN'    { return (Find-GitMingwBin) }
    'BG_PERF_DIR'         { return (Get-SuiteValue 'BG_REPO_ROOT') }
    'BG_OUT_DIR'          { return (Get-SuiteValue 'BG_REPO_ROOT') }
    'BG_ASSET_CACHE_DIR'  { return '' }
    'BG_PERF_GLOB'        { return (Join-Path (Get-SuiteValue 'BG_PERF_DIR') 'perf_*_dd*.csv') }
    'BG_SCRATCH_DIR'      { return [System.IO.Path]::GetTempPath() }
    default               { return '' }
  }
}
