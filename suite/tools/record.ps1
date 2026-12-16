# tools/record.ps1 - "Record a session" (OpenSuite menu). PURE ASCII. DRAFT r1.
# Mirrors the project's record kit ("RECORD HERE.cmd"): the same environment, the same 20 GB free-space floor, the
# same one-word venue name. The recorder is read only at process start, so this is always a fresh launch of OpenGirl. The person logs in themselves at OpenGirl's login screen; nothing here types,
# stores or reads a password, and no login is ever automated. Privacy filtering is ON by default in the viewer
# (OPENGIRL_NETCAP_PRIVACY=0 would turn it off; this script never sets it).
# Output: <suiteRoot>\captures\<venue>_<yyyyMMdd_HHmm>.nrpcap. When the recording ends, OpenGirl writes the asset bundle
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
# EXIT: 0 started, 3 refused (not in this release / not on this platform / no gates yet / no exe / low disk / bad venue
# name / already recording), 5 not confirmed at the PC.
param([Parameter(Mandatory = $true)][string]$Exe, [string]$Venue = '')
function Confirm-AtPc([string]$text) {
  # WScript.Shell Popup: 4 Yes/No + 32 question + 256 No is the default + 4096 on top of other windows; 6 = Yes
  try { return [int]((New-Object -ComObject WScript.Shell).Popup($text, 120, 'OpenSuite: start a recording?', 4388)) } catch { return -1 }
}
. (Join-Path $PSScriptRoot 'opengirl_env.ps1')   # [NAME-SCRUB] pre-rename setting names still read
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
$gates = $null
try { $gates = (Get-Content -Raw -LiteralPath (Join-Path $root '.suite\gates.json') | ConvertFrom-Json).gates } catch { $gates = $null }
if (-not $gates) { Write-Output 'The Suite has not checked this release yet: start OpenSuite once, then try again.'; exit 3 }
if ($gates.record_platform_ok -eq $false) { Write-Output 'Recording isn''t supported on Linux yet.'; exit 3 }
if ($gates.record_supported -ne $true) { Write-Output 'Recording isn''t in this release yet.'; exit 3 }
if (-not (Test-Path -LiteralPath $Exe -PathType Leaf)) { Write-Output ('No OpenGirl exe at ' + $Exe + '. Run OpenSuite again to repair it.'); exit 3 }
if ($env:OPENGIRL_NETCAPTURE_PATH) { Write-Output 'A recording is already set up in this environment; refusing to start a second one.'; exit 3 }

$capDir = Join-Path $root 'captures'
New-Item -ItemType Directory -Force -Path $capDir | Out-Null
$drive = (Get-Item -LiteralPath $capDir).PSDrive
$freeGB = [Math]::Floor($drive.Free / 1GB)
if ($freeGB -lt 20) { Write-Output ('Only ' + $freeGB + ' GB free on ' + $drive.Name + ': a recording needs at least 20 GB. Free some space, then try again.'); exit 3 }

if (-not $Venue) { $Venue = Read-Host 'One word for where you are recording (e.g. sandbox, club, home)' }
if ($Venue -notmatch '^[A-Za-z0-9-]{1,32}$') { Write-Output 'Please use one word: letters, digits or a dash, up to 32 characters.'; exit 3 }
$cap = Join-Path $capDir ($Venue + '_' + (Get-Date -Format 'yyyyMMdd_HHmm') + '.nrpcap')
$ans = Confirm-AtPc ("OpenGirl is about to open on this screen with its recorder on (venue: " + $Venue + ").`n`n" +
  "You log in yourself, and the session is recorded on this PC (chat, IMs and names filtered out).`n`n" +
  "Press Yes only if you are at this PC and you asked for this recording.")
if ($ans -ne 6) { Write-Output '[record] Not started: nobody confirmed at the PC (the box on its screen was answered No, or not answered in 2 minutes).'; exit 5 }

$extra = @{}
$envFile = Join-Path $PSScriptRoot 'record_env.json'
if (Test-Path -LiteralPath $envFile) {
  $j = Get-Content -Raw -LiteralPath $envFile | ConvertFrom-Json
  foreach ($p in $j.PSObject.Properties) {
    if ($p.Name -notmatch '^(OPENGIRL_[A-Z0-9_]+|START_LOC)$') { Write-Output ('record_env.json: refusing unexpected name ' + $p.Name); exit 3 }
    if ($p.Name -in @('OPENGIRL_NETCAPTURE_PATH', 'OPENGIRL_NETCAP_PRIVACY')) { continue }
    $extra[$p.Name] = [string]$p.Value
  }
}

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
Write-Output ('[record] done: ' + $cap + $(if (Test-Path -LiteralPath $bundle) { ' (asset bundle written)' } else { ' (NO asset bundle: offline replay will refuse it)' }))
exit 0
