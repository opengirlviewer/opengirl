# opengirl_env.ps1 - dot-source near the top of a script that READS OPENGIRL_* settings.
# [NAME-SCRUB 2026-12-16] Settings were renamed from the old project prefix to OPENGIRL_.
# For each old-prefix variable in this process, copy its value to the OPENGIRL_ name
# when that name is unset or empty (OPENGIRL_ wins when both are set). The old variable
# is left as it was. Same rule as src/OpenGirl/Env.hs and engine/opengirl_env.h.
$ogLegacyEnvPrefix = 'BABYGIRL_'   # [NAME-SCRUB] the one place this script names the old prefix
foreach ($ogOld in @(Get-ChildItem env: | Where-Object { $_.Name -like "$ogLegacyEnvPrefix*" })) {
  $ogNew = 'OPENGIRL_' + $ogOld.Name.Substring($ogLegacyEnvPrefix.Length)
  if ([string]::IsNullOrEmpty([Environment]::GetEnvironmentVariable($ogNew)) -and -not [string]::IsNullOrEmpty($ogOld.Value)) {
    Set-Item -Path "env:$ogNew" -Value $ogOld.Value
  }
}
Remove-Variable -Name ogOld, ogNew -ErrorAction SilentlyContinue

# True for a setting name under either prefix. Scripts that WIPE settings before a run use it,
# so an old-prefix variable left in the environment cannot leak into the run.
function Test-OgEnvName([string]$Name) { return ($Name -like 'OPENGIRL_*') -or ($Name -like "$ogLegacyEnvPrefix*") }

# [ROW61 2026-12-16] VIEWER EXE NAME, both generations. A kit cut before the rename holds the old exe name, and that
# exe reads only old-prefix settings, shows the old window class and ran under the old task prefix. Leg harnesses
# (tools/agent_leg_launch.ps1, tools/bench_lock.ps1, tools/viewer_close.ps1, tools/BoxName/*.ps1) ask these helpers
# instead of naming the exe. opengirl always wins when both are present.
$ogLegacyExeStem = 'babygirl'            # [NAME-SCRUB] old exe / process name (old pins)
$ogLegacyWindowClass = 'BabygirlHWorld'  # [NAME-SCRUB] old main-window class (old pins)
$ogLegacyTaskPrefix = 'BabygirlLeg_'     # [NAME-SCRUB] old BoxName leg task prefix (tasks made before the harness moved)
function Get-OgViewerProcNames { return @('opengirl', $ogLegacyExeStem) }
function Get-OgViewerExeNames { return @('opengirl.exe', ($ogLegacyExeStem + '.exe')) }
function Test-OgViewerExeName([string]$Name) { return ((Get-OgViewerExeNames) -contains $Name) }   # -contains = case-insensitive
function Get-OgViewerCimFilter { return ((Get-OgViewerExeNames | ForEach-Object { "Name='" + $_ + "'" }) -join ' OR ') }
function Get-OgWindowClasses { return @('OpenGirlWorld', $ogLegacyWindowClass) }
function Get-OgLegTaskPatterns { return @('OpenGirlLeg_*', ($ogLegacyTaskPrefix + '*')) }
# Full path of the viewer exe a kit dir holds (opengirl.exe first), or '' when it holds neither.
function Resolve-OgViewerExe([string]$Dir) {
  foreach ($n in (Get-OgViewerExeNames)) { $p = Join-Path $Dir $n; if (Test-Path -LiteralPath $p -PathType Leaf) { return $p } }
  return ''
}
function Test-OgLegacyViewerExe([string]$ExePath) { return ((Split-Path $ExePath -Leaf) -ieq ($ogLegacyExeStem + '.exe')) }
# "NAME=VALUE" under the old prefix -> the same pair under OPENGIRL_ (anything else is returned as is).
function ConvertTo-OgEnvPair([string]$Pair) {
  if ($Pair -like "$ogLegacyEnvPrefix*") { return ('OPENGIRL_' + $Pair.Substring($ogLegacyEnvPrefix.Length)) }
  return $Pair
}
# For an OLD exe only: copy every OPENGIRL_ setting in this process to its old-prefix name (the old exe reads no
# OPENGIRL_ name). Call it right before the viewer starts; the names are Test-OgEnvName names, so a launcher's
# own env restore drops them again.
function Copy-OgEnvToLegacy {
  foreach ($e in @(Get-ChildItem env: | Where-Object { $_.Name -like 'OPENGIRL_*' })) {
    Set-Item -Path ('env:' + $ogLegacyEnvPrefix + $e.Name.Substring(9)) -Value $e.Value
  }
}
