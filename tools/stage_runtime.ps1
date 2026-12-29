# tools/stage_runtime.ps1 - put the DLLs and shaders a built opengirl.exe needs beside it: run.bat's copy step alone. PURE ASCII.
#
# "cabal build exe:opengirl" leaves the exe without them, and run.bat, which copies them, also opens the viewer and waits for
# a person. An agent (or a script) runs this after a build, then tools\replay.ps1 or a selftest. It starts nothing.
#
#   powershell -NoProfile -ExecutionPolicy Bypass -File tools\stage_runtime.ps1 [-Exe <opengirl.exe>]
#   -Exe default: the exe of this clone's last 'cabal build exe:opengirl'
# EXIT: 0 everything is beside the exe | 3 no built exe | 4 something is missing in this clone, or could not be copied (named).
param([string]$Exe = '')
$ErrorActionPreference = 'Stop'
$repo = Split-Path -Parent $PSScriptRoot
if (-not $Exe -and (Get-Command cabal -ErrorAction SilentlyContinue)) {
  Push-Location -LiteralPath $repo; $ErrorActionPreference = 'Continue'
  try { $Exe = (@(& cabal list-bin exe:opengirl 2>$null) | Select-Object -Last 1) } finally { $ErrorActionPreference = 'Stop'; Pop-Location }
}
$Exe = "$Exe".Trim()
if (-not $Exe -or -not (Test-Path -LiteralPath $Exe -PathType Leaf)) { Write-Output "[stage] FAIL: no built opengirl.exe ($Exe): run  cabal build exe:opengirl  first"; exit 3 }
$dir = Split-Path -Parent (Resolve-Path -LiteralPath $Exe).Path
$bad = @(); $n = 0; $same = 0
function Put([string]$from, [string]$toDir) {
  $to = Join-Path $toDir (Split-Path -Leaf $from)
  if ((Test-Path -LiteralPath $to) -and (Get-FileHash -LiteralPath $to).Hash -eq (Get-FileHash -LiteralPath $from).Hash) { $script:same++; return }
  try { Copy-Item -LiteralPath $from -Destination $to -Force; $script:n++ } catch { $script:bad += ((Split-Path -Leaf $from) + ' (could not be copied: is OpenGirl running?)') }
}
# The same files as run.bat. libopenjp2.dll is an older name of openjp2.dll: copied when a clone has it, not needed.
foreach ($f in 'sl-engine-dll.dll', 'openjp2.dll', 'libgcc_s_seh-1.dll', 'libmpg123-0.dll', 'libc++.dll', 'libunwind.dll', 'libwinpthread-1.dll', 'libopenjp2.dll') {
  $p = Join-Path $repo $f
  if (Test-Path -LiteralPath $p -PathType Leaf) { Put $p $dir }
  elseif ($f -eq 'sl-engine-dll.dll') { $bad += "$f (run build_engine.sh)" }
  elseif ($f -ne 'libopenjp2.dll') { $bad += "$f (run tools\fetch_runtime_dlls.ps1)" }
}
# Some GHC installs link zlib1.dll into the exe, most do not. That script looks, and copies it when it is needed.
$zl = Join-Path $PSScriptRoot 'stage_ellie_zlib.ps1'
if (Test-Path -LiteralPath $zl) {
  $ErrorActionPreference = 'Continue'; $said = @(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $zl -ViewerExe $Exe 2>&1); $rc = $LASTEXITCODE; $ErrorActionPreference = 'Stop'
  if ($rc -ne 0) { $bad += 'zlib1.dll (this exe needs it: copy it from the mingw folder of your GHC beside the exe)' }
}
$sh = Join-Path $dir 'shaders'; New-Item -ItemType Directory -Force -Path $sh | Out-Null
$spv = @(Get-ChildItem -LiteralPath (Join-Path $repo 'shaders') -Filter '*.spv' -File -ErrorAction SilentlyContinue)
if ($spv.Count) { foreach ($f in $spv) { Put $f.FullName $sh } } else { $bad += 'shaders\*.spv (run build_engine.sh)' }
if ($bad.Count) { Write-Output ('[stage] FAIL: ' + ($bad -join '; ')); exit 4 }
Write-Output "[stage] OK: $n files copied, $same already the same, beside $Exe"
exit 0
