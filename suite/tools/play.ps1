# tools/play.ps1 -Which pinned|workspace - start OpenGirl (OpenSuite menu). PURE ASCII.
# pinned    = the exe in runtime\, the release pinned in opengirl.lock (what start.ps1 downloaded and verified)
# workspace = the exe built from the person's own checkout in opengirl\
# Both paths come from .suite\gates.json (paths.runtimeExe / paths.workspaceExe), which start.ps1 writes: start.ps1 is
# the one place that names the exe file.
# workspace: 'cabal build' alone leaves the exe without its DLLs and shaders (run.bat stages them), so this script copies
# the same files from the checkout beside the exe first. The engine DLL and the shaders must be there, or nothing starts.
# A normal launch: the person logs in at OpenGirl's own login screen. No arguments, no automation.
# EXIT: 0 started, 3 no such exe (run Suite.bat again, or build your checkout), 4 your build lacks its engine DLL, a
#       runtime DLL or the shaders.
param([ValidateSet('pinned', 'workspace')][string]$Which = 'pinned')
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
$exe = ''; $work = ''
$g = Join-Path $root '.suite\gates.json'
if (Test-Path -LiteralPath $g) {
  try {
    $paths = (Get-Content -Raw -LiteralPath $g | ConvertFrom-Json).paths
    $work = [string]$paths.workspaceRoot
    $exe = [string]$(if ($Which -eq 'pinned') { $paths.runtimeExe } else { $paths.workspaceExe })
  } catch { $exe = '' }
}
if (-not $exe -or -not (Test-Path -LiteralPath $exe -PathType Leaf)) {
  Write-Output ('No OpenGirl exe for "' + $Which + '" (' + $exe + '). Run Suite.bat again, or build your checkout first.')
  exit 3
}
if ($Which -eq 'workspace' -and $work) {
  $dir = Split-Path -Parent $exe
  # The same list as run.bat. A file that cannot be copied (OpenGirl already runs from here) is left as it is.
  foreach ($n in @('sl-engine-dll.dll', 'libmpg123-0.dll', 'libc++.dll', 'libunwind.dll', 'libwinpthread-1.dll', 'libopenjp2.dll', 'openjp2.dll', 'libgcc_s_seh-1.dll')) {
    $f = Join-Path $work $n
    if (Test-Path -LiteralPath $f -PathType Leaf) { try { Copy-Item -Force -LiteralPath $f -Destination $dir } catch { } }
  }
  $sh = Join-Path $dir 'shaders'; New-Item -ItemType Directory -Force -Path $sh | Out-Null
  foreach ($f in @(Get-ChildItem -LiteralPath (Join-Path $work 'shaders') -Filter '*.spv' -File -ErrorAction SilentlyContinue)) { try { Copy-Item -Force -LiteralPath $f.FullName -Destination $sh } catch { } }
  $lack = @('sl-engine-dll.dll', 'openjp2.dll' | Where-Object { -not (Test-Path -LiteralPath (Join-Path $dir $_) -PathType Leaf) })
  if (-not @(Get-ChildItem -LiteralPath $sh -Filter '*.spv' -File).Count) { $lack += 'shaders\*.spv' }
  if ($lack.Count) {
    Write-Output ('Your build lacks ' + ($lack -join ', ') + '. In ' + $work + ' run build_engine.sh (engine and shaders) and tools\fetch_runtime_dlls.ps1 (the other DLLs); AGENTS.md there, section 2.')
    exit 4
  }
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
