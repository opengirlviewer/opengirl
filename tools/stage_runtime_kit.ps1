# stage_runtime_kit.ps1 — put everything a freshly built opengirl.exe needs beside it.
# The bare-directory launch trap (0xC0000135 / silent void / shader-abort) has burned agents
# repeatedly (banked: quirk-worktree-exe-needs-gcc-runtime-dlls; owner flagged again 08-25).
# One command closes the class:
#   powershell -File tools\stage_runtime_kit.ps1 -ExeDir <dir with opengirl.exe> -WorktreeRoot <repo root of that build>
# Donor for runtime DLLs: -DonorDir (default: this clone's own last-built exe dir, which every
# box keeps complete). Shaders come from the worktree's own engine build (never a stale
# tracked dir, never another lineage's build).
param(
  [Parameter(Mandatory=$true)][string]$ExeDir,
  [Parameter(Mandatory=$true)][string]$WorktreeRoot,
  [string]$DonorDir = ''
)
$ErrorActionPreference = 'Stop'
# The viewer exe is opengirl.exe; a build from before the 2026-12-16 rename has babygirl.exe (still staged the same way).
$viewerNames = @('opengirl.exe', 'babygirl.exe')
if (-not ($viewerNames | Where-Object { Test-Path (Join-Path $ExeDir $_) })) { throw "no opengirl.exe (or babygirl.exe) in $ExeDir" }

if (-not $DonorDir) {
  $self = Split-Path -Parent $PSScriptRoot   # repo root of this script's clone
  $DonorDir = Get-ChildItem (Join-Path $self 'dist-newstyle') -Recurse -File -ErrorAction SilentlyContinue |
    Where-Object { $viewerNames -contains $_.Name } |
    Sort-Object LastWriteTime -Descending | Select-Object -First 1 | ForEach-Object { $_.DirectoryName }
  if (-not $DonorDir) { throw 'no donor exe dir found; pass -DonorDir (any complete previously-launched kit)' }
}

$dlls = @('sl-engine-dll.dll','libc++.dll','libunwind.dll','libwinpthread-1.dll','libgcc_s_seh-1.dll',
          'libstdc++-6.dll','libmpg123-0.dll','libopenjp2.dll','openjp2.dll','zlib1.dll')
$copied = 0; $missing = @()
foreach ($d in $dlls) {
  if (Test-Path (Join-Path $ExeDir $d)) { continue }
  $src = Join-Path $DonorDir $d
  if (Test-Path $src) { Copy-Item $src $ExeDir; $copied++ } else { $missing += $d }
}
# NVJ-DELETE (2026-10-28): the engine no longer loads the nvJPEG2000 / CUDA runtime DLLs.
# A reused exe dir may still hold copies from an older kit; remove them so a staged kit
# holds neither (that absence is part of the fix arm's control).
$dropped = 0
foreach ($d in @('cudart64_12.dll','nvjpeg2k_0.dll')) {
  $stale = Join-Path $ExeDir $d
  if (Test-Path $stale) { Remove-Item -LiteralPath $stale -Force; $dropped++ }
}
# Engine DLL preference: the WORKTREE'S OWN build outranks the donor's (lineage correctness).
foreach ($eb in @('engine\build_clang','engine\build')) {
  $own = Join-Path $WorktreeRoot "$eb\sl-engine-dll.dll"
  if (Test-Path $own) { Copy-Item $own $ExeDir -Force; break }
}
# Shaders: worktree's own engine build only.
$shSrc = $null
foreach ($eb in @('engine\build_clang\shaders','engine\build\shaders')) {
  $p = Join-Path $WorktreeRoot $eb
  if (Test-Path $p) { $shSrc = $p; break }
}
if (-not $shSrc) { throw "no built shaders under $WorktreeRoot\engine\build* - build the engine first" }
$shDst = Join-Path $ExeDir 'shaders'
New-Item -ItemType Directory -Force $shDst | Out-Null
Copy-Item (Join-Path $shSrc '*.spv') $shDst -Force
$n = (Get-ChildItem $shDst -Filter *.spv).Count
foreach ($d in @('cache','hudcache')) { New-Item -ItemType Directory -Force (Join-Path $ExeDir $d) | Out-Null }

"staged: +$copied dlls (missing from donor: $($missing -join ',')), -$dropped stale CUDA dlls, $n shaders, cache dirs ready"
if ($n -lt 56) { Write-Warning "shader count $n < 56 - engine build may be stale for this lineage" }
if ($missing.Count -gt 0) {
  Write-Warning 'runtime DLLs missing from donor - launch may 0xC0000135'
}
