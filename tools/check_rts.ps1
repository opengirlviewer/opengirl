# tools/check_rts.ps1 - which GHC runtime did this finished opengirl.exe link: ours (four fixes) or GHC's stock one?
# PURE ASCII (PS 5.1).
#
# WHY: opengirlH.cabal links the viewer with -Lintegration/rts/lib, where tools\fetch_rts.ps1 puts our copy of GHC 9.12.2's
# threaded runtime. When that file is missing the linker finds GHC's own copy instead and says NOTHING. The stock runtime
# can freeze the viewer and slowly uses more memory (integration/rts/README.md). So ask the finished program itself.
#
# HOW: disassemble five runtime functions in the exe (llvm-objdump from GHC's own mingw\bin):
#   freeze fix  updateRemembSetPushStack: the stock build waits on a register it never reloads (cmpl $2048, %r8d); the
#               fixed build reads the flag from memory each time (movzwl 46(...), four or more)
#   memory fix  resizeNurseriesEach: a function of its own only in the fixed build; the stock build inlines it away
#   crash fix   updateRemembSetPushApStack_: a function that only our newer copy has
#   exit fix    nonmovingConcurrentMarkWorker: the fixed build loads the worker's state and compares the register
#               (cmpl $1, %eax, twice); the stock build compares it in memory (cmpl $1, ...(%rip), once)
# Our first copy (release ghc-rts-9.12.2-r1) has only the freeze and the memory fix. It is named OLDER and is not a pass.
#
#   powershell -NoProfile -ExecutionPolicy Bypass -File tools\check_rts.ps1 [-Exe <opengirl.exe>] [-BinDir <ghc>\mingw\bin]
#   -Exe default: the exe of this clone's last 'cabal build exe:opengirl'
# Prints ONE line: "[rts] OURS: ...", "[rts] OURS, OLDER: ...", "[rts] STOCK: ..." or "[rts] UNKNOWN: ...".
# EXIT: 0 ours (all four fixes) | 12 ours, but the older copy (no crash fix, no exit fix) | 13 stock (freeze or memory fix
# missing) | 14 unknown (no exe, no tool, stripped exe, a mix we never made). Only 0 is a pass.
param([string]$Exe = '', [string]$BinDir = '')
$ErrorActionPreference = 'Continue'
function Out-Line([string]$word, [int]$rc, [string]$why) { Write-Output ($word + $why); exit $rc }

if (-not $Exe) {
  if (Get-Command cabal -ErrorAction SilentlyContinue) {
    Push-Location -LiteralPath (Split-Path -Parent $PSScriptRoot)
    try { $Exe = ([string](@(& cabal list-bin exe:opengirl 2>$null) | Select-Object -Last 1)).Trim() } finally { Pop-Location }
  }
  if (-not $Exe) { Out-Line '[rts] UNKNOWN: ' 14 'no -Exe given, and cabal names no built opengirl.exe' }
}
if (-not (Test-Path -LiteralPath $Exe -PathType Leaf)) { Out-Line '[rts] UNKNOWN: ' 14 ('no such file: ' + $Exe) }

$dirs = @()
if ($BinDir) { $dirs += $BinDir }
else {
  if ($env:OPENGIRL_CLANGXX) { $dirs += (Split-Path -Parent $env:OPENGIRL_CLANGXX) }
  if (Get-Command ghc -ErrorAction SilentlyContinue) {
    $lib = ([string](@(& ghc --print-libdir 2>$null) | Select-Object -Last 1)).Trim()
    if ($lib) { $dirs += (Join-Path (Split-Path -Parent $lib) 'mingw\bin') }
  }
  $dirs += 'C:\ghcup\ghc\9.12.2\mingw\bin'
}
$od = $dirs | ForEach-Object { Join-Path $_ 'llvm-objdump.exe' } | Where-Object { Test-Path -LiteralPath $_ } | Select-Object -First 1
if (-not $od) { Out-Line '[rts] UNKNOWN: ' 14 ('llvm-objdump.exe not found in: ' + ($dirs -join '; ') + ' (pass -BinDir <ghc>\mingw\bin)') }

$cur = ''; $n = @{}; $spin = 0; $load = 0; $stReg = 0; $stMem = 0
& $od -d --no-show-raw-insn '--disassemble-symbols=updateRemembSetPushStack,resizeNurseriesEach,resizeNurseriesFixed,updateRemembSetPushApStack_,nonmovingConcurrentMarkWorker' $Exe 2>$null | ForEach-Object {
  $l = [string]$_
  if ($l -match '^[0-9a-f]+ <([^>]+)>:') { $cur = $Matches[1]; $n[$cur] = 0 }
  elseif ($cur -and $l -match '^\s*[0-9a-f]+:\s+\S') {
    $n[$cur]++
    if ($cur -eq 'updateRemembSetPushStack') {
      if ($l -match 'cmpl\s+\$(2048|0x800),\s*%r\d+d') { $spin++ }
      if ($l -match 'movzwl\s+(46|0x2e)\(') { $load++ }
    }
    if ($cur -eq 'nonmovingConcurrentMarkWorker') {
      if ($l -match 'cmpl\s+\$(1|0x1),\s*%eax') { $stReg++ }
      if ($l -match 'cmpl\s+\$(1|0x1),\s*\S*\(%rip\)') { $stMem++ }
    }
  }
}
if (-not $n['updateRemembSetPushStack'] -or -not $n['resizeNurseriesFixed']) {
  Out-Line '[rts] UNKNOWN: ' 14 ('the runtime functions are not in ' + $Exe + ' (stripped, or not a threaded GHC 9.12.2 program)')
}
$freeze = if ($spin -gt 0) { 'missing' } elseif ($load -ge 4) { 'present' } else { 'unclear' }
$memory = if ($n['resizeNurseriesEach']) { 'present' } else { 'missing' }
$crash = if ($n['updateRemembSetPushApStack_']) { 'present' } else { 'missing' }
$leave = if ($stReg -eq 2 -and $stMem -eq 0) { 'present' } elseif ($stReg -eq 0 -and $stMem -eq 1) { 'missing' } else { 'unclear' }
$facts = 'freeze fix ' + $freeze + ', memory fix ' + $memory + ', crash fix ' + $crash + ', exit fix ' + $leave + ' in ' + $Exe
if ($freeze -eq 'unclear') { Out-Line '[rts] UNKNOWN: ' 14 $facts }
if ($freeze -eq 'present' -and $memory -eq 'present') {
  if ($crash -eq 'present' -and $leave -eq 'present') { Out-Line '[rts] OURS: ' 0 $facts }
  if ($crash -eq 'missing' -and $leave -eq 'missing') {
    Out-Line '[rts] OURS, OLDER: ' 12 ($facts + '. Run tools\fetch_rts.ps1, then build again.')
  }
  Out-Line '[rts] UNKNOWN: ' 14 $facts
}
Out-Line '[rts] STOCK: ' 13 ($facts + '. This viewer can freeze or slowly use more memory. Run tools\fetch_rts.ps1, then build again.')
