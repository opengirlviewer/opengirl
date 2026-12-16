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
