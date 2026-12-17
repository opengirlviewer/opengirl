# tools/play.ps1 -Which pinned|workspace - start OpenGirl (OpenSuite menu). PURE ASCII.
# pinned    = the exe in runtime\, the release pinned in opengirl.lock (what start.ps1 downloaded and verified)
# workspace = the exe built from the person's own checkout in opengirl\
# Both paths come from .suite\gates.json (paths.runtimeExe / paths.workspaceExe), which start.ps1 writes: start.ps1 is
# the one place that names the exe file.
# A normal launch: the person logs in at OpenGirl's own login screen. No arguments, no automation.
# EXIT: 0 started, 3 no such exe (run Suite.bat again, or build your checkout).
param([ValidateSet('pinned', 'workspace')][string]$Which = 'pinned')
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
$exe = ''
$g = Join-Path $root '.suite\gates.json'
if (Test-Path -LiteralPath $g) {
  try {
    $paths = (Get-Content -Raw -LiteralPath $g | ConvertFrom-Json).paths
    $exe = [string]$(if ($Which -eq 'pinned') { $paths.runtimeExe } else { $paths.workspaceExe })
  } catch { $exe = '' }
}
if (-not $exe -or -not (Test-Path -LiteralPath $exe -PathType Leaf)) {
  Write-Output ('No OpenGirl exe for "' + $Which + '" (' + $exe + '). Run Suite.bat again, or build your checkout first.')
  exit 3
}
# BLOCKS until the viewer exits (menu contract: the menu tracks only this script, minimised while it runs).
# OpenGirl is a console program: started plainly it brings a black console window along. CreateNoWindow gives it a
# console with no window (what start.ps1 does for the menu); its own window is not affected.
$psi = New-Object Diagnostics.ProcessStartInfo
$psi.FileName = $exe
$psi.WorkingDirectory = (Split-Path -Parent $exe)
$psi.UseShellExecute = $false
$psi.CreateNoWindow = $true
$p = [Diagnostics.Process]::Start($psi)
$p.WaitForExit()
exit 0
