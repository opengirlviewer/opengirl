# fetch_runtime_dlls.ps1 - put the runtime DLLs a SOURCE build needs to RUN into the repo root.
#
# The viewer and engine you build from source load third-party DLLs at run time (OpenJPEG, mpg123, the LLVM and
# GCC runtimes). The repository does not carry them. This script takes them from the release zip pinned in
# tools/runtime_dlls.txt, checks every file's sha256 against that list, and copies them into the repo root, where
# run.bat stages them beside the exe. Anything missing or wrong stops it with an error and a non-zero exit.
# It never copies sl-engine-dll.dll: build_engine.sh builds your own, and the release's copy would overwrite it.
#
#   powershell -File tools\fetch_runtime_dlls.ps1                     # download the pinned release zip
#   powershell -File tools\fetch_runtime_dlls.ps1 -From <zip|folder>  # use a release zip or unpacked kit you have
#   powershell -File tools\fetch_runtime_dlls.ps1 -MakeList -From <zip> -ReleaseUrl <url>
#                                                    # maintainers: write tools/runtime_dlls.txt from a release zip
#   -MakeList refuses a zip whose DLLs (other than sl-engine-dll.dll) are not exactly the DLL rows of the
#   "What the Windows kit ships" table in THIRD-PARTY-NOTICES.md: no DLL ships without its notice.
# Exit: 0 ok | 2 list or usage problem | 3 download or zip problem | 4 a DLL is missing or its sha256 is wrong.
param([string]$From = '', [string]$List = '', [switch]$MakeList, [string]$ReleaseUrl = '')
$ErrorActionPreference = 'Stop'
$ProgressPreference = 'SilentlyContinue'
$repo = Split-Path -Parent $PSScriptRoot
if (-not $List) { $List = Join-Path $PSScriptRoot 'runtime_dlls.txt' }
$Never = 'sl-engine-dll.dll'
Add-Type -AssemblyName System.IO.Compression.FileSystem

function Fail([int]$code, [string]$msg) { [Console]::Error.WriteLine('[fetch-runtime] FAIL: ' + $msg); exit $code }
function Say([string]$msg) { Write-Output ('[fetch-runtime] ' + $msg) }
function Sha([string]$path) { (Get-FileHash -LiteralPath $path -Algorithm SHA256).Hash.ToLowerInvariant() }
function ShaStream($stream) {
  $h = [System.Security.Cryptography.SHA256]::Create()
  try { return (($h.ComputeHash($stream) | ForEach-Object { $_.ToString('x2') }) -join '') } finally { $h.Dispose() }
}
function ZipDlls($zip) {
  # leaf name (lower case) -> entry, for every *.dll in the zip; a name found twice is refused.
  $m = @{}
  foreach ($e in $zip.Entries) {
    if ($e.Name -notmatch '\.dll$') { continue }
    $k = $e.Name.ToLowerInvariant()
    if ($m.ContainsKey($k)) { Fail 3 ('the zip holds ' + $e.Name + ' twice: ' + $m[$k].FullName + ' and ' + $e.FullName) }
    $m[$k] = $e
  }
  return $m
}

# ---- maintainers: write the list from a release zip ----
if ($MakeList) {
  if (-not $From -or -not (Test-Path -LiteralPath $From -PathType Leaf)) { Fail 2 '-MakeList needs -From <release zip>' }
  if (-not $ReleaseUrl) { Fail 2 '-MakeList needs -ReleaseUrl <the URL the zip is published at>' }
  $zsha = Sha $From
  $zip = [System.IO.Compression.ZipFile]::OpenRead((Resolve-Path -LiteralPath $From).Path)
  try {
    $m = ZipDlls $zip
    $notices = Join-Path $repo 'THIRD-PARTY-NOTICES.md'
    if (-not (Test-Path -LiteralPath $notices -PathType Leaf)) { Fail 2 ('not found: ' + $notices + ' (-MakeList checks the zip against its kit table)') }
    $inKit = $false; $noted = @{}
    foreach ($ln in [System.IO.File]::ReadAllLines($notices)) {
      if ($ln -match '^#{2,3} ') { $inKit = ($ln -match '^## What the Windows kit ships'); continue }
      if ($inKit -and ($ln -match '^\|\s*`([^`/\\]+\.dll)`\s*\|')) { $noted[$Matches[1].ToLowerInvariant()] = $true }
    }
    if ($noted.Count -eq 0) { Fail 2 ('no DLL rows under "What the Windows kit ships" in ' + $notices) }
    $have = @($m.Keys | Where-Object { $_ -ne $Never })
    $extra = @($have | Where-Object { -not $noted.ContainsKey($_) } | Sort-Object)
    $lack = @($noted.Keys | Where-Object { $have -notcontains $_ } | Sort-Object)
    if ($extra.Count -or $lack.Count) {
      Fail 3 ('the zip''s DLLs differ from the kit table in THIRD-PARTY-NOTICES.md. In the zip, not in the notices: ' +
              $(if ($extra.Count) { $extra -join ', ' } else { 'none' }) + '. In the notices, not in the zip: ' +
              $(if ($lack.Count) { $lack -join ', ' } else { 'none' }) + '.')
    }
    $lines = @('# Runtime DLLs a source build needs to run. tools/fetch_runtime_dlls.ps1 reads this file.',
               '# Written by fetch_runtime_dlls.ps1 -MakeList from the release zip; do not edit by hand.',
               ('release_url ' + $ReleaseUrl), ('zip_sha256 ' + $zsha))
    foreach ($k in ($m.Keys | Sort-Object)) {
      if ($k -eq $Never) { continue }
      $s = $m[$k].Open(); try { $lines += ((ShaStream $s) + '  ' + $m[$k].Name) } finally { $s.Dispose() }
    }
  } finally { $zip.Dispose() }
  if ($lines.Count -le 4) { Fail 3 ('no DLLs (other than ' + $Never + ') in ' + $From) }
  [System.IO.File]::WriteAllText($List, (($lines -join "`n") + "`n"), (New-Object System.Text.UTF8Encoding $false))
  Say ('wrote ' + $List + ': ' + ($lines.Count - 4) + ' DLLs, zip sha256 ' + $zsha)
  exit 0
}

# ---- read the list ----
if (-not (Test-Path -LiteralPath $List -PathType Leaf)) { Fail 2 ('list not found: ' + $List) }
$url = ''; $zipSha = ''; $want = [ordered]@{}; $n = 0
foreach ($raw in [System.IO.File]::ReadAllLines($List)) {
  $n++; $t = $raw.Trim()
  if ($t -eq '' -or $t.StartsWith('#')) { continue }
  if ($t -match '^release_url\s+(\S+)$') { $url = $Matches[1]; continue }
  if ($t -match '^zip_sha256\s+(\S+)$') { $zipSha = $Matches[1].ToLowerInvariant(); continue }
  if ($t -match '^([0-9a-fA-F]{64})\s+(\S+)$') {
    $name = $Matches[2]
    if ($name -ieq $Never) { Fail 2 ($List + ':' + $n + ' lists ' + $Never + '; never copy it, your build makes its own') }
    if ($name -match '[\\/]') { Fail 2 ($List + ':' + $n + ': a plain file name is expected, not a path') }
    $want[$name] = $Matches[1].ToLowerInvariant(); continue
  }
  Fail 2 ($List + ':' + $n + ': unreadable line')
}
if ($want.Count -eq 0) { Fail 2 ($List + ' lists no DLLs yet: the release is not pinned in this checkout') }

# ---- the source: a folder, a local zip, or the pinned download ----
$zip = $null; $folder = ''
if ($From) {
  if (Test-Path -LiteralPath $From -PathType Container) { $folder = (Resolve-Path -LiteralPath $From).Path }
  elseif (Test-Path -LiteralPath $From -PathType Leaf) { $zipPath = (Resolve-Path -LiteralPath $From).Path }
  else { Fail 3 ('-From not found: ' + $From) }
} else {
  if (-not $url -or $url -eq 'UNSET') { Fail 2 ($List + ' has no release_url: use -From <release zip or folder>') }
  if ($zipSha -notmatch '^[0-9a-f]{64}$') { Fail 2 ($List + ' has no zip_sha256') }
  $zipPath = Join-Path $env:TEMP ('opengirl-runtime-' + $zipSha.Substring(0, 16) + '.zip')
  if ((Test-Path -LiteralPath $zipPath) -and ((Sha $zipPath) -eq $zipSha)) { Say ('using the already downloaded ' + $zipPath) }
  else {
    [Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12
    Say ('downloading ' + $url)
    try { Invoke-WebRequest -UseBasicParsing -Uri $url -OutFile $zipPath } catch { Fail 3 ('download failed: ' + $_.Exception.Message) }
  }
}
if (-not $folder) {
  if ($zipSha -match '^[0-9a-f]{64}$') {
    $got = Sha $zipPath
    if ($got -ne $zipSha) { Fail 4 ('zip sha256 is ' + $got + ', the list pins ' + $zipSha + ' (' + $zipPath + ')') }
  }
  try { $zip = [System.IO.Compression.ZipFile]::OpenRead($zipPath) } catch { Fail 3 ('not a readable zip: ' + $zipPath) }
}

# ---- copy, check, place ----
$placed = 0; $same = 0
try {
  $m = if ($zip) { ZipDlls $zip } else { $null }
  foreach ($name in $want.Keys) {
    $dest = Join-Path $repo $name
    if ((Test-Path -LiteralPath $dest) -and ((Sha $dest) -eq $want[$name])) { $same++; continue }
    $part = $dest + '.part'
    if ($zip) {
      $k = $name.ToLowerInvariant()
      if (-not $m.ContainsKey($k)) { Fail 4 ($name + ' is not in ' + $zipPath) }
      [System.IO.Compression.ZipFileExtensions]::ExtractToFile($m[$k], $part, $true)
    } else {
      $hits = @(Get-ChildItem -LiteralPath $folder -Recurse -File -Filter $name)
      if ($hits.Count -ne 1) { Fail 4 ($name + ' found ' + $hits.Count + ' times under ' + $folder + ' (need exactly 1)') }
      Copy-Item -LiteralPath $hits[0].FullName -Destination $part -Force
    }
    $got = Sha $part
    if ($got -ne $want[$name]) {
      Remove-Item -LiteralPath $part -Force
      Fail 4 ($name + ': sha256 is ' + $got + ', the list pins ' + $want[$name])
    }
    Move-Item -LiteralPath $part -Destination $dest -Force
    $placed++
  }
} finally { if ($zip) { $zip.Dispose() } }
Say ('OK: ' + $want.Count + ' runtime DLLs in ' + $repo + ' (' + $placed + ' copied, ' + $same + ' already there); all sha256 match ' + $List)
exit 0
