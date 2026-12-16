# tools/clone_setup.ps1 - one-time setup for a clone that is NOT at LocalDir (lane-SUITE B1, 2026-12-13).
# PURE ASCII.
#
# WHY: opengirlH.cabal links mpg123 through "extra-lib-dirs: LocalDir/libs". That path stays as it is:
#   - it must be ABSOLUTE: ghc-pkg refuses to register a library whose library dir is relative;
#   - tools/remote_build_BoxName.ps1 (Patch-Cabal) rewrites that exact literal to each build slot's own libs dir.
# A clone anywhere else gets the same tracked libs\ dir through cabal.project.local (gitignored). Cabal ADDS a
# project-level extra-lib-dirs to the package's own, so the fleet line is untouched and a missing LocalDir/libs
# only draws a cabal warning.
#
# WHAT: writes <repo>\cabal.project.local =
#     -- written by tools/clone_setup.ps1 ...
#     package opengirlH
#       extra-lib-dirs: <repo>/libs
# It never overwrites a cabal.project.local it did not write (first-line marker). A clone at LocalDir needs
# nothing: exit 0, no file written.
#
# USAGE: powershell -NoProfile -ExecutionPolicy Bypass -File tools\clone_setup.ps1 [-Check]
#   -Check  print what would be written, write nothing.
# EXIT: 0 ok / nothing to do, 2 not a full opengirlH clone, 3 refused (foreign cabal.project.local).
param([switch]$Check)
$ErrorActionPreference = 'Stop'

$repo   = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).Path.TrimEnd('\')
$libs   = Join-Path $repo 'libs'
$target = Join-Path $repo 'cabal.project.local'
$marker = '-- written by tools/clone_setup.ps1'

if (-not (Test-Path -LiteralPath (Join-Path $repo 'opengirlH.cabal'))) {
  Write-Output ('[clone-setup] FAIL: no opengirlH.cabal in ' + $repo); exit 2
}
if (-not (Test-Path -LiteralPath (Join-Path $libs 'libmpg123.a'))) {
  Write-Output ('[clone-setup] FAIL: ' + $libs + '\libmpg123.a is missing (partial or sparse checkout?)'); exit 2
}
if ($repo -ieq 'LocalDir') {
  Write-Output '[clone-setup] OK: this clone is LocalDir; opengirlH.cabal already names its libs dir. Nothing written.'
  exit 0
}

$libsFwd = $libs.Replace('\', '/')
# cabal splits list fields on whitespace: quote a path that contains any.
$value = $libsFwd
if ($libsFwd -match '\s') { $value = '"' + $libsFwd + '"' }
$body = [string[]]@(
  ($marker + ' (lane-SUITE B1). Safe to delete; re-run the script to recreate.'),
  'package opengirlH',
  ('  extra-lib-dirs: ' + $value)
)

if (Test-Path -LiteralPath $target) {
  $first = @(Get-Content -LiteralPath $target -TotalCount 1)
  if ($first.Count -eq 0 -or -not ([string]$first[0]).StartsWith($marker)) {
    Write-Output ('[clone-setup] REFUSED: ' + $target + ' exists and was not written by this script.')
    Write-Output '[clone-setup] Add these two lines to it yourself:'
    Write-Output ('    ' + $body[1])
    Write-Output ('    ' + $body[2])
    exit 3
  }
}

if ($Check) {
  Write-Output ('[clone-setup] CHECK: would write ' + $target + ' with extra-lib-dirs: ' + $value)
  exit 0
}
[IO.File]::WriteAllLines($target, $body, (New-Object Text.UTF8Encoding($false)))
Write-Output ('[clone-setup] OK: wrote ' + $target + ' (extra-lib-dirs: ' + $value + ')')
exit 0
