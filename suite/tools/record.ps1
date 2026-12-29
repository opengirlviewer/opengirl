# tools/record.ps1 - "Record a session" (OpenSuite menu). PURE ASCII. DRAFT r1.
# Mirrors the project's record kit ("RECORD HERE.cmd"): the same environment, the same 20 GB free-space floor, the
# same one-word venue name. The recorder is read only at process start, so this is always a fresh launch of OpenGirl. The person logs in themselves at OpenGirl's login screen; nothing here types,
# stores or reads a password, and no login is ever automated. Privacy filtering is ON by default in the viewer
# (OPENGIRL_NETCAP_PRIVACY=0 would turn it off; this script never sets it).
# Output: <suiteRoot>\captures\<venue>_<yyyyMMdd>_<n>.nrpcap. When the recording ends, OpenGirl writes the asset bundle
# <same>.nrpcap.assets\ beside it (needed for an offline replay).
# Extra environment: tools\record_env.json (the kit's START_LOC and OPENGIRL_CACHE_CAP_GB), kept as data so it follows
# the official record kit. Gate (menu): live only when opengirl.lock says the pinned runtime carries the recorder.
# SOMEONE AT THE PC: Claude Code windows are reachable from a phone (Remote Control), so a
# recording could otherwise be started with nobody at the PC, or hand a stranger at the PC a viewer that records them.
# Before anything starts, a Yes/No box opens on THIS PC's screen (default No; no answer in 2 minutes = No). Every path
# meets it: the menu's Record button, the opensuite tool, a shell. No argument or environment variable skips it.
# GATE: this script reads .suite\gates.json itself, the same gates the menu greys the Record row on
# and suite_start_recording refuses on, so running it directly can never start a recording the menu shows greyed.
# No gates.json, or one that cannot be read, = refused (deny by default).
# RECORD BUILD ONLY (seal review M3, 2026-12-20): only the OpenSuite record build seals what it records. The development
# build records everything in the clear, and the user build has no recorder. The exe's own bytes tell the three apart,
# before anything starts (Get-ExeFlavor). Anything but the record build, or an exe that cannot be read, = refused.
# EXIT: 0 recorded, 1 closed before a login (no recording), 6 recorded but no asset folder, 3 refused (not in this release / not on this platform / no gates yet / no exe / not the record build /
# low disk / bad venue name / already recording), 5 not confirmed at the PC.
# -Hold (the menu passes it): wait for Enter before any exit but 0. Selftest: tools/record_test.ps1.
param([Parameter(Mandatory = $true)][string]$Exe, [string]$Venue = '', [switch]$Hold)
# Stop-Here: the menu runs this script in a console window of its own, which closes the moment the script ends, so a
# message on the way out could not be read. The menu passes -Hold: then a stop that is not a success waits for Enter.
function Stop-Here([int]$code) {
  if ($Hold -and $code -ne 0) { try { [void](Read-Host 'Press Enter to close this window') } catch { } }
  exit $code
}
function Confirm-AtPc([string]$text) {
  # WScript.Shell Popup: 4 Yes/No + 32 question + 256 No is the default + 4096 on top of other windows; 6 = Yes
  try { return [int]((New-Object -ComObject WScript.Shell).Popup($text, 120, 'OpenSuite: start a recording?', 4388)) } catch { return -1 }
}
function Get-ExeFlavor([string]$path) {
  # 'dev' / 'capture' / 'user' / 'unreadable'. The same markers as the project's tools/devtools_absence_scan.ps1:
  # BG_DEVTOOLS_BUILD is the dev build's canary (dev only); the seal writer's close line is in the record build and the
  # dev build, never in the user build. Latin-1 maps each byte to one char, so an ordinal IndexOf is an exact byte search.
  try { $bytes = [IO.File]::ReadAllBytes($path) } catch { return 'unreadable' }
  $text = [Text.Encoding]::GetEncoding(28591).GetString($bytes); $bytes = $null
  if ($text.IndexOf('BG_DEVTOOLS_BUILD', [StringComparison]::Ordinal) -ge 0) { return 'dev' }
  if ($text.IndexOf('[NetCap] seal: bodies_sealed=', [StringComparison]::Ordinal) -ge 0) { return 'capture' }
  return 'user'
}
function Get-RecordingPath([string]$dir, [string]$venue, [string]$day) {
  # The name says the place, the day (of Greenwich, as in the file itself) and which recording of that day it is, no time of day. A number that any file of a
  # recording has is taken.
  for ($n = 1; ; $n++) {
    $path = Join-Path $dir ($venue + '_' + $day + '_' + $n + '.nrpcap')
    $taken = @('', '.idx', '.meshfetch.jsonl', '.rendermaterials.jsonl', '.assets' | Where-Object { Test-Path -LiteralPath ($path + $_) })
    if ($taken.Count -eq 0) { return $path }   # counted: the first ending is empty, and an empty text alone reads as "nothing"
  }
}
. (Join-Path $PSScriptRoot 'opengirl_env.ps1')   # [NAME-SCRUB] pre-rename setting names still read
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
$gates = $null
try { $gates = (Get-Content -Raw -LiteralPath (Join-Path $root '.suite\gates.json') | ConvertFrom-Json).gates } catch { $gates = $null }
if (-not $gates) { Write-Output 'The Suite has not checked this release yet: start OpenSuite once, then try again.'; Stop-Here 3 }
if ($gates.record_platform_ok -eq $false) { Write-Output 'Recording isn''t supported on Linux yet.'; Stop-Here 3 }
if ($gates.record_supported -ne $true) { Write-Output 'Recording isn''t in this release yet.'; Stop-Here 3 }
if (-not (Test-Path -LiteralPath $Exe -PathType Leaf)) { Write-Output ('No OpenGirl exe at ' + $Exe + '. Run OpenSuite again to repair it.'); Stop-Here 3 }
$flavor = Get-ExeFlavor $Exe
if ($flavor -ne 'capture') {
  Write-Output ('[record] REFUSED: ' + $(switch ($flavor) {
    'dev'   { 'this OpenGirl is a development build. It would record everything in the clear, asset files included.' }
    'user'  { 'this OpenGirl has no recorder (it is the user build).' }
    default { 'could not read ' + $Exe + ' to check which build it is.' } }) + ' Recording needs the OpenSuite record build.')
  Stop-Here 3
}
if ($env:OPENGIRL_NETCAPTURE_PATH) { Write-Output 'A recording is already set up in this environment; refusing to start a second one.'; Stop-Here 3 }

$capDir = Join-Path $root 'captures'
New-Item -ItemType Directory -Force -Path $capDir | Out-Null
$drive = (Get-Item -LiteralPath $capDir).PSDrive
$freeGB = [Math]::Floor($drive.Free / 1GB)
if ($freeGB -lt 20) { Write-Output ('Only ' + $freeGB + ' GB free on ' + $drive.Name + ': a recording needs at least 20 GB. Free some space, then try again.'); Stop-Here 3 }

if (-not $Venue) {
  # Typed here: three tries, so a space in the name does not end it all.
  for ($try = 1; $try -le 3; $try++) {
    $Venue = Read-Host 'One word for where you are recording (e.g. sandbox, club, home)'
    if ($Venue -match '^[A-Za-z0-9-]{1,32}$') { break }
    if ($try -lt 3) { Write-Output 'One word, please: letters, digits or a dash, up to 32 characters.' }
  }
}
if ($Venue -notmatch '^[A-Za-z0-9-]{1,32}$') { Write-Output 'Please use one word: letters, digits or a dash, up to 32 characters.'; Stop-Here 3 }
$ans = Confirm-AtPc ("OpenGirl is about to open on this screen with its recorder on (venue: " + $Venue + ").`n`n" +
  "You log in yourself, and the session is recorded on this PC (chat and IMs emptied; names, the IDs of people and the session's access links replaced by stand-ins; textures and meshes sealed to this Windows user).`n`n" +
  "A recording can show who was there. Names are replaced, but people can still be recognized by their clothes, their skin and the shape of their body. Treat it like a photo of the people around you: keep it for yourself and do not post it. It also shows where and on which day it was made.`n`n" +
  "Press Yes only if you are at this PC and you asked for this recording.")
if ($ans -ne 6) { Write-Output '[record] Not started: nobody confirmed at the PC (the box on its screen was answered No, or not answered in 2 minutes).'; Stop-Here 5 }

$extra = @{}
$envFile = Join-Path $PSScriptRoot 'record_env.json'
if (Test-Path -LiteralPath $envFile) {
  $j = Get-Content -Raw -LiteralPath $envFile | ConvertFrom-Json
  foreach ($p in $j.PSObject.Properties) {
    if ($p.Name -notmatch '^(OPENGIRL_[A-Z0-9_]+|START_LOC)$') { Write-Output ('record_env.json: refusing unexpected name ' + $p.Name); Stop-Here 3 }
    if ($p.Name -in @('OPENGIRL_NETCAPTURE_PATH', 'OPENGIRL_NETCAP_PRIVACY')) { continue }
    $extra[$p.Name] = [string]$p.Value
  }
}

$cap = Get-RecordingPath $capDir $Venue ([DateTime]::UtcNow.ToString('yyyyMMdd', [Globalization.CultureInfo]::InvariantCulture))
$all = @{ OPENGIRL_NETCAPTURE_PATH = $cap }
foreach ($k in $extra.Keys) { $all[$k] = $extra[$k] }
$saved = @{}
foreach ($k in $all.Keys) { $saved[$k] = [Environment]::GetEnvironmentVariable($k, 'Process'); [Environment]::SetEnvironmentVariable($k, $all[$k], 'Process') }
try {
  $p = Start-Process -FilePath $Exe -WorkingDirectory (Split-Path -Parent $Exe) -PassThru
} finally {
  foreach ($k in $saved.Keys) { [Environment]::SetEnvironmentVariable($k, $saved[$k], 'Process') }
}
Write-Output ('[record] OpenGirl started with the recorder on (privacy filter on). Log in yourself; recording to ' + $cap)
Write-Output '[record] Quit OpenGirl normally to finish: it then writes the asset bundle. This window waits until then.'
# BLOCKS until the viewer exits (menu contract: the menu tracks only this script, minimised while it runs).
$p.WaitForExit()
$bundle = $cap + '.assets'
if (-not (Test-Path -LiteralPath $cap -PathType Leaf)) {
  # The recorder makes the file at login: closed at the login screen, there is none.
  Write-Output '[record] Nothing was recorded: OpenGirl closed before you were logged in.'
  Stop-Here 1
}
if (-not (Test-Path -LiteralPath $bundle)) {
  Write-Output ('[record] The recording is ' + $cap + ', but its asset folder was not written (OpenGirl did not quit normally?). Replay needs that folder: record it again.')
  Stop-Here 6
}
Write-Output ('[record] done: ' + $cap + ' (asset bundle written). Press Replay to play it.')
exit 0
