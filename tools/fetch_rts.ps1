# tools/fetch_rts.ps1 - put our fixed copy of GHC's runtime where the viewer build links it.
# PURE ASCII (PS 5.1).
#
# opengirlH.cabal links opengirl.exe with -Lintegration/rts/lib. The file that belongs there, libHSrts-1.0.2_thr.a, is GHC
# 9.12.2's threaded runtime with four fixes (integration/rts/README.md says which, and how to build it yourself). It is a
# binary, so the public repository does not carry it: this script takes it from the release zip pinned in
# tools/rts_runtime.txt, checks its sha256, and puts it in place. WITHOUT IT the build links GHC's stock runtime and says
# nothing; tools\check_rts.ps1 tells you which one a finished opengirl.exe has.
#
#   powershell -NoProfile -ExecutionPolicy Bypass -File tools\fetch_rts.ps1                    # download the pinned zip
#   powershell -NoProfile -ExecutionPolicy Bypass -File tools\fetch_rts.ps1 -From <zip|.a>     # use a file you have
#
# cabal does not notice a changed runtime (no source file changed), so a viewer that is already built would keep the old
# one. When this script puts a new file in place it therefore removes that exe and cabal's "already built" note for it:
# the next build links again, and compiles nothing that did not change.
# Exit: 0 ok | 2 pin file or usage problem | 3 download or zip problem | 4 wrong sha256.
param([string]$From = '')
$ErrorActionPreference = 'Stop'
$ProgressPreference = 'SilentlyContinue'
$repo = Split-Path -Parent $PSScriptRoot
$pin = Join-Path $PSScriptRoot 'rts_runtime.txt'
$name = 'libHSrts-1.0.2_thr.a'
$destDir = Join-Path $repo 'integration\rts\lib'
$dest = Join-Path $destDir $name
Add-Type -AssemblyName System.IO.Compression.FileSystem

function Fail([int]$code, [string]$msg) { [Console]::Error.WriteLine('[fetch-rts] FAIL: ' + $msg); exit $code }
function Say([string]$msg) { Write-Output ('[fetch-rts] ' + $msg) }
function Sha([string]$path) { (Get-FileHash -LiteralPath $path -Algorithm SHA256).Hash.ToLowerInvariant() }

if (-not (Test-Path -LiteralPath $pin -PathType Leaf)) { Fail 2 ('pin file not found: ' + $pin) }
$url = ''; $zipSha = ''; $want = ''; $n = 0
foreach ($raw in [IO.File]::ReadAllLines($pin)) {
  $n++; $t = $raw.Trim()
  if ($t -eq '' -or $t.StartsWith('#')) { continue }
  if ($t -match '^release_url\s+(\S+)$') { $url = $Matches[1] }
  elseif ($t -match '^zip_sha256\s+([0-9a-fA-F]{64})$') { $zipSha = $Matches[1].ToLowerInvariant() }
  elseif ($t -match ('^([0-9a-fA-F]{64})\s+' + [regex]::Escape($name) + '$')) { $want = $Matches[1].ToLowerInvariant() }
  else { Fail 2 ($pin + ':' + $n + ': unreadable line') }
}
if (-not $want -or -not $zipSha) { Fail 2 ($pin + ' does not pin the zip and ' + $name) }

if ((Test-Path -LiteralPath $dest) -and ((Sha $dest) -eq $want)) { Say ('OK: ' + $dest + ' is already the pinned one; nothing changed'); exit 0 }

$src = ''
if ($From) {
  if (-not (Test-Path -LiteralPath $From -PathType Leaf)) { Fail 3 ('-From not found: ' + $From) }
  $src = (Resolve-Path -LiteralPath $From).Path
} else {
  if (-not $url -or $url -eq 'UNSET') { Fail 2 ($pin + ' has no release_url: use -From <zip>') }
  $src = Join-Path $env:TEMP ('opengirl-rts-' + $zipSha.Substring(0, 16) + '.zip')
  if ((Test-Path -LiteralPath $src) -and ((Sha $src) -eq $zipSha)) { Say ('using the already downloaded ' + $src) }
  else {
    [Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12
    Say ('downloading ' + $url)
    try { Invoke-WebRequest -UseBasicParsing -Uri $url -OutFile $src } catch { Fail 3 ('download failed: ' + $_.Exception.Message) }
  }
  $got = Sha $src
  if ($got -ne $zipSha) { Fail 4 ('zip sha256 is ' + $got + ', ' + $pin + ' pins ' + $zipSha + ' (' + $src + ')') }
}

New-Item -ItemType Directory -Force -Path $destDir | Out-Null
$part = $dest + '.part'
if ($src -match '\.a$') { Copy-Item -LiteralPath $src -Destination $part -Force }
else {
  try { $zip = [IO.Compression.ZipFile]::OpenRead($src) } catch { Fail 3 ('not a readable zip: ' + $src) }
  try {
    $hit = @($zip.Entries | Where-Object { $_.Name -ceq $name })
    if ($hit.Count -ne 1) { Fail 3 ($name + ' found ' + $hit.Count + ' times in ' + $src + ' (need exactly 1)') }
    [IO.Compression.ZipFileExtensions]::ExtractToFile($hit[0], $part, $true)
  } finally { $zip.Dispose() }
}
$got = Sha $part
if ($got -ne $want) { Remove-Item -LiteralPath $part -Force; Fail 4 ($name + ': sha256 is ' + $got + ', ' + $pin + ' pins ' + $want) }
Move-Item -LiteralPath $part -Destination $dest -Force

$relink = 0
$plat = Join-Path $repo 'dist-newstyle\build\x86_64-windows\ghc-9.12.2'
if (Test-Path -LiteralPath $plat) {
  foreach ($p in @(Get-ChildItem -LiteralPath $plat -Directory -Filter 'opengirlH-*')) {
    $x = Join-Path $p.FullName 'x\opengirl'
    foreach ($f in 'build\opengirl\opengirl.exe', 'cache\build') {
      $q = Join-Path $x $f
      if (Test-Path -LiteralPath $q -PathType Leaf) {
        try { Remove-Item -LiteralPath $q -Force; $relink++ } catch { Fail 3 ('cannot remove ' + $q + ' (is OpenGirl running?). Close it and delete that file, or your viewer keeps the old runtime.') }
      }
    }
  }
}
Say ('OK: ' + $dest + ' (sha256 matches the pin)' + $(if ($relink) { '. Your built viewer had the other runtime: the next build links it again.' } else { '' }))
exit 0
