# tools/qc_local.ps1 - build and run the QC suite on THIS machine, with the fleet's verdict rules (lane-SUITE D1,
# 2026-12-13). PURE ASCII.
#
# The fleet runs QC on BoxName through tools\remote_build.ps1 -Qc (remote_build_BoxName.ps1: build 'properties', build and
# run 'm31-gate-phase01', build every other test-suite compile-only, then Write-QcSummary). This is the same sequence
# and the same verdict on one machine, for contributors and fresh clones. Nothing in the fleet calls it.
#
# NEEDS: cabal + GHC 9.12.2 on PATH; the engine built and deployed (./build_engine.sh: the repo-root sl-engine-dll.dll,
# and engine\build-oa1-channel\libsl-engine-dll.dll.a, which the suites link); a clone outside LocalDir has run
# tools\clone_setup.ps1 once.
# BUILD DIR: dist-newstyle\qc (inside the gitignored dist-newstyle). Separate on purpose: --enable-tests changes the
# package configuration, so sharing the default builddir would rebuild the viewer on the next run.bat.
# RUNTIME: the suites run from the repo root with the repo root on PATH (engine DLL, openjp2.dll). openjp2.dll needs
# libgcc_s_seh-1.dll: taken from the repo root, else $env:OPENGIRL_LIBGCC, else Git for Windows' mingw64, and staged
# in <OutDir>\runtime (not a whole mingw bin dir on PATH, which would shadow other DLLs).
#
# VERDICT (as remote_build_BoxName.ps1 Write-QcSummary): PASS = 'All properties passed.' + every group below printed
# '<group> properties passed.' + no '*** Failed' / '*** Gave up' + the m31 gate passed (rc 0 and a '^M31_GATE PASS '
# line) + every other test-suite compiled. FAIL = any failure. INCOMPLETE = neither (e.g. the run died early).
# properties.exe exits 1 AFTER a full pass when oracle\oracle_firestorm.jsonl is absent (its last step reads that file,
# which is never distributed): that exit is reported, not counted as a failure.
#
# USAGE: powershell -NoProfile -ExecutionPolicy Bypass -File tools\qc_local.ps1 [-NoBuild] [-SkipCompileOnly]
#          [-OutDir <dir>] [-IgnoreBenchLock] [-SummarizeOnly]
#   -NoBuild          run the suites already built in dist-newstyle\qc (the compile-only suites are then not
#                     checked, so the verdict cannot be PASS)
#   -SkipCompileOnly  do not build the other test-suites (the verdict then says so and cannot be PASS)
#   -SummarizeOnly    re-read an earlier run's files in -OutDir and print the verdict; builds and runs nothing
#   -IgnoreBenchLock  run although <repo>\.bench-lock (or $env:OPENGIRL_BENCH_LOCK) exists
#   -PrebuiltDir <d>  PREBUILT mode (the installed OpenSuite, 12-13): run <d>\properties.exe, the tag's own
#                     prebuilt suite, against the runtime DLLs in -RuntimeDir (default <d>\..\runtime). No cabal, no
#                     build, no source tree; cwd = -OutDir (default <d>\qc-local). The m31 gate scans src\ and test\ (a
#                     source gate), so it is SKIP here; the compile-only suites were built and gated at the tag build.
#                     The summary says mode=prebuilt. <d>\sha.txt (one line), when present, names the tag's sha.
# EXIT: 0 PASS, 1 FAIL, 2 INCOMPLETE, 3 precondition or build failure, 4 bench lock held.
param([switch]$NoBuild, [switch]$SkipCompileOnly, [string]$OutDir = '', [switch]$IgnoreBenchLock, [switch]$SummarizeOnly,
      [string]$PrebuiltDir = '', [string]$RuntimeDir = '')
. (Join-Path $PSScriptRoot 'opengirl_env.ps1')   # [NAME-SCRUB] pre-rename setting names still read
$ErrorActionPreference = 'Stop'

$repo = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).Path.TrimEnd('\')
$builddir = 'dist-newstyle/qc'
if ($PrebuiltDir) {
  if (-not (Test-Path -LiteralPath $PrebuiltDir -PathType Container)) { Write-Output ('[qc-local] FAIL: no prebuilt dir ' + $PrebuiltDir); exit 3 }
  $PrebuiltDir = (Resolve-Path -LiteralPath $PrebuiltDir).Path.TrimEnd('\')
  if (-not $OutDir) { $OutDir = Join-Path $PrebuiltDir 'qc-local' }
}
if (-not $OutDir) { $OutDir = Join-Path $repo 'dist-newstyle\qc-local' }
New-Item -ItemType Directory -Force -Path $OutDir | Out-Null
$Groups = @('LLCommon', 'LLXml', 'LLCoreHttp', 'LLMessage', 'LLFilesystem', 'LLPrimitive', 'LLImage', 'LLCharacter',
            'LLAppearance', 'LLWindow', 'Viewer')   # the same list as remote_build_BoxName.ps1 Write-QcSummary
function Say([string]$m) { Write-Output ('[qc-local] ' + $m) }
function Rec([string]$k, [string]$v) { Add-Content -LiteralPath (Join-Path $OutDir 'qc_state.txt') -Value ($k + '=' + $v) -Encoding ascii }
function ReadState {
  $h = @{}
  $f = Join-Path $OutDir 'qc_state.txt'
  if (Test-Path -LiteralPath $f) { foreach ($l in @(Get-Content -LiteralPath $f)) { $i = $l.IndexOf('='); if ($i -gt 0) { $h[$l.Substring(0, $i)] = $l.Substring($i + 1) } } }
  return $h
}
function ReadLines([string]$name) { $f = Join-Path $OutDir $name; if (Test-Path -LiteralPath $f) { return @(Get-Content -LiteralPath $f) } else { return @() } }

# Run a process with stdout/stderr to files; returns its exit code (124 = killed at the cap; the whole tree is killed).
function Invoke-Logged([string]$exe, [string[]]$argv, [string]$name, [int]$capSec, [switch]$Idle, [string]$Cwd = $repo) {
  $o = Join-Path $OutDir ($name + '.out.txt'); $e = Join-Path $OutDir ($name + '.err.txt')
  $sp = @{ FilePath = $exe; WorkingDirectory = $Cwd; PassThru = $true; NoNewWindow = $true; RedirectStandardOutput = $o; RedirectStandardError = $e }
  if ($argv.Count -gt 0) { $sp.ArgumentList = $argv }
  $p = Start-Process @sp
  $null = $p.Handle
  if ($Idle) { try { $p.PriorityClass = 'Idle' } catch { } }
  if ($capSec -gt 0) {
    if (-not $p.WaitForExit($capSec * 1000)) {
      Start-Process -FilePath 'taskkill.exe' -ArgumentList @('/T', '/F', '/PID', [string]$p.Id) -NoNewWindow -Wait -RedirectStandardOutput (Join-Path $OutDir 'taskkill.txt')
      return 124
    }
  } else { $p.WaitForExit() }
  return $p.ExitCode
}

function Write-Verdict {
  $st = ReadState
  $lines = ReadLines 'properties.out.txt'
  $errL = ReadLines 'properties.err.txt'
  $ok = @($lines | Where-Object { $_ -match '^\+\+\+ OK' }).Count
  $failL = @($lines | Where-Object { $_ -match '^\*\*\* Failed' }).Count
  $gave = @($lines | Where-Object { $_ -match '^\*\*\* Gave up' }).Count
  $failed = @(); $cur = ''; $prev = ''
  foreach ($l in $lines) {
    if ($l -match '^Testing: (.+)$') { $cur = $Matches[1].Trim() } elseif ($l -match '^=== ') { $cur = '' }
    if ($l -match '^\*\*\* (Failed|Gave up)') { $failed += $(if ($cur) { $cur } else { 'near: ' + $prev.Trim() }) }
    if ($l.Trim()) { $prev = $l }
  }
  $grp = foreach ($g in $Groups) {
    $s = if ($lines -contains ($g + ' properties passed.')) { 'passed' } elseif ($lines -contains ($g + ' properties FAILED.')) { 'FAILED' } else { 'not-run' }
    $g + '=' + $s
  }
  $top = if ($lines -contains 'All properties passed.') { 'passed' } elseif ($lines -contains 'Some properties FAILED.') { 'FAILED' } else { 'not-run' }
  $allGroups = ($top -eq 'passed') -and -not ($grp -match '=(FAILED|not-run)$')
  $xc = if ($st.ContainsKey('properties.rc')) { [int]$st['properties.rc'] } else { $null }
  $note = ''
  if ($xc -eq -1073741515) { $note = 'DLL-NOT-FOUND (0xC0000135: the exe never started; a runtime DLL is missing, not a test result)' }
  elseif ($xc -eq 124) { $note = 'TIMEOUT (60 min)' }
  elseif ($xc -eq 1 -and @($errL | Where-Object { $_ -match 'oracle_firestorm\.jsonl: openBinaryFile: does not exist' }).Count -gt 0) {
    $note = 'exit-1-is-the-final-oracle-step (the oracle file is absent by design; it runs after every property group)'
  }
  # A real m31 / compile failure makes the QC FAIL whatever the properties said (as the remote build's ExtraFail);
  # a gate that was skipped or never ran only stops a PASS (INCOMPLETE).
  $hardFail = $false; $missing = $false; $extra = @()
  $m31 = if ($st.ContainsKey('m31.result')) { $st['m31.result'] } else { 'not run' }
  $comp = if ($st.ContainsKey('compile.result')) { $st['compile.result'] } else { 'not run' }
  $extra += ('m31 gate: ' + $m31); $extra += ('compile-only suites: ' + $comp)
  if ($m31 -match '^(FAIL|BUILD-FAIL)') { $hardFail = $true } elseif ($m31 -notmatch '^(PASS|SKIP)') { $missing = $true }
  if ($comp -match '=FAIL\(') { $hardFail = $true } elseif ($comp -match '^(SKIPPED|not run)') { $missing = $true }
  $verdict = if ($failed.Count -gt 0 -or $top -eq 'FAILED' -or ($grp -match '=FAILED$')) { 'FAIL' } elseif ($allGroups) { 'PASS' } else { 'INCOMPLETE' }
  if ($hardFail) { $verdict = 'FAIL' } elseif ($verdict -eq 'PASS' -and $missing) { $verdict = 'INCOMPLETE' }
  $sum = @(
    # The verdict is line 1: the OpenSuite menu shows a summary's first line (MENU_SPEC rule 9).
    ('verdict=' + $verdict + ' exit=' + $(if ($null -eq $xc) { 'not-run' } else { $xc }) + $(if ($st['mode'] -eq 'prebuilt') { ' mode=prebuilt' } else { '' }) + $(if ($note) { ' note=' + $note } else { '' })),
    ('[QC-LOCAL] repo=' + $repo + ' at=' + (Get-Date -Format 'yyyy-MM-dd HH:mm:ss') + ' host=' + $env:COMPUTERNAME + ' sha=' + $st['sha']),
    ('quickcheck results: ok=' + $ok + ' failed=' + $failL + ' gaveUp=' + $gave),
    ('top-level block (Main.allProperties): ' + $top + ' ; groups: ' + ($grp -join ' ')),
    ('failed properties: ' + $(if ($failed.Count) { $failed -join ' | ' } else { 'none' }))
  ) + $extra
  if ($st['mode'] -eq 'prebuilt') { $sum += 'mode=prebuilt (the tag''s prebuilt properties suite on this machine; the source gates need an OpenGirl checkout)' }
  [IO.File]::WriteAllLines((Join-Path $OutDir 'qc_summary.txt'), [string[]]$sum, (New-Object Text.UTF8Encoding($false)))
  foreach ($l in $sum) { Write-Output $l }
  switch ($verdict) { 'PASS' { exit 0 } 'FAIL' { exit 1 } default { exit 2 } }
}

if ($SummarizeOnly) { Write-Verdict }

# 0. Bench lock: a heavy build must not run while a perf measurement holds this box.
$locks = @((Join-Path $repo '.bench-lock')); if ($env:OPENGIRL_BENCH_LOCK) { $locks += $env:OPENGIRL_BENCH_LOCK }
foreach ($lk in $locks) {
  if (Test-Path -LiteralPath $lk) {
    $holder = [string](@(Get-Content -LiteralPath $lk -TotalCount 1) | Select-Object -First 1)
    if (-not $IgnoreBenchLock) { Say ('REFUSED: bench lock held: ' + $lk + ' : ' + $holder); exit 4 }
    Say ('WARNING: bench lock ignored (-IgnoreBenchLock): ' + $lk + ' : ' + $holder)
  }
}

# PREBUILT mode (see USAGE): its own short path, then the same verdict. The source path below is untouched by it.
if ($PrebuiltDir) {
  $propsExe = Join-Path $PrebuiltDir 'properties.exe'
  if (-not $RuntimeDir) { $RuntimeDir = Join-Path (Split-Path -Parent $PrebuiltDir) 'runtime' }
  foreach ($f in @($propsExe, (Join-Path $RuntimeDir 'sl-engine-dll.dll'), (Join-Path $RuntimeDir 'openjp2.dll'))) {
    if (-not (Test-Path -LiteralPath $f -PathType Leaf)) { Say ('FAIL: missing ' + $f); exit 3 }
  }
  $RuntimeDir = (Resolve-Path -LiteralPath $RuntimeDir).Path.TrimEnd('\')
  Remove-Item -LiteralPath (Join-Path $OutDir 'qc_state.txt') -ErrorAction SilentlyContinue
  $shaF = Join-Path $PrebuiltDir 'sha.txt'
  Rec 'sha' $(if (Test-Path -LiteralPath $shaF) { ([string](Get-Content -LiteralPath $shaF -TotalCount 1)).Trim() } else { 'unknown' })
  Rec 'mode' 'prebuilt'
  $oldPath = $env:PATH
  $env:PATH = $RuntimeDir + ';' + $env:PATH
  try {
    Say ('running ' + $propsExe + ' (prebuilt; runtime DLLs from ' + $RuntimeDir + ') ...')
    $t = Get-Date
    $xc = Invoke-Logged $propsExe @() 'properties' 3600 -Cwd $OutDir
    Rec 'properties.rc' $xc
    Say ('properties: exit=' + $xc + ' (' + [int]((Get-Date) - $t).TotalSeconds + ' s)')
  } finally { $env:PATH = $oldPath }
  Rec 'm31.result' 'SKIP (a source gate: it scans src\ and test\, so it needs an OpenGirl checkout)'
  Rec 'compile.result' 'n/a (prebuilt: every suite was built and gated when the tag was built)'
  Write-Verdict
}

# 1. Preconditions.
$cabalCmd = Get-Command cabal -ErrorAction SilentlyContinue
if (-not $cabalCmd) { Say 'FAIL: cabal is not on PATH'; exit 3 }
$cabalExe = $cabalCmd.Source
$dll = Join-Path $repo 'sl-engine-dll.dll'
$imp = Join-Path $repo 'engine\build-oa1-channel\libsl-engine-dll.dll.a'
foreach ($f in @($dll, $imp, (Join-Path $repo 'openjp2.dll'))) {
  if (-not (Test-Path -LiteralPath $f)) { Say ('FAIL: missing ' + $f + ' (build and deploy the engine: ./build_engine.sh)'); exit 3 }
}
if ((Get-Item -LiteralPath $dll).LastWriteTime -gt (Get-Item -LiteralPath $imp).LastWriteTime.AddMinutes(1)) {
  Say 'WARNING: sl-engine-dll.dll is newer than engine\build-oa1-channel\libsl-engine-dll.dll.a; if they do not match, run ./build_engine.sh --copy'
}
$cabalText = [IO.File]::ReadAllText((Join-Path $repo 'opengirlH.cabal'))
$suites = @([regex]::Matches($cabalText, '(?m)^test-suite\s+(\S+)\s*$') | ForEach-Object { $_.Groups[1].Value })
if (-not ($suites -contains 'properties')) { Say 'FAIL: no test-suite properties in opengirlH.cabal'; exit 3 }
$others = @($suites | Where-Object { $_ -ne 'properties' -and $_ -ne 'm31-gate-phase01' })

Remove-Item -LiteralPath (Join-Path $OutDir 'qc_state.txt') -ErrorAction SilentlyContinue
$sha = ''
# A tree with no .git of its own (a release export, an installed OpenSuite's opengirl\) names its source commit in
# .export_source_sha; git is asked only when this tree IS a checkout (never a parent folder's repo).
$expF = Join-Path $repo '.export_source_sha'
if (Test-Path -LiteralPath (Join-Path $repo '.git')) {
  try { $ea = $ErrorActionPreference; $ErrorActionPreference = 'Continue'; $sha = [string](& git -C $repo rev-parse --short=9 HEAD 2>$null) } catch { } finally { $ErrorActionPreference = $ea }
} elseif (Test-Path -LiteralPath $expF -PathType Leaf) {
  $sha = ([string](Get-Content -LiteralPath $expF -TotalCount 1)).Trim()
  if ($sha -match '^[0-9a-fA-F]{9,40}$') { $sha = $sha.Substring(0, 9) } else { $sha = '' }
}
Rec 'sha' $(if ($sha) { $sha.Trim() } else { 'unknown' })
$bd = '--builddir=' + $builddir

# 2. Build.
if (-not $NoBuild) {
  foreach ($ts in @('properties') + $(if ($suites -contains 'm31-gate-phase01') { @('m31-gate-phase01') } else { @() })) {
    Say ('building ' + $ts + ' ...')
    $t = Get-Date
    $rc = Invoke-Logged $cabalExe @('build', $ts, '--enable-tests', $bd) ('build_' + $ts) 0
    Say ('build ' + $ts + ': rc=' + $rc + ' (' + [int]((Get-Date) - $t).TotalSeconds + ' s; log ' + (Join-Path $OutDir ('build_' + $ts + '.err.txt')) + ')')
    if ($rc -ne 0 -and $ts -eq 'properties') { Rec 'properties.build' ('FAIL rc=' + $rc); Say 'FAIL: the properties suite did not build'; exit 3 }
    if ($rc -ne 0) { Rec 'm31.result' ('BUILD-FAIL rc=' + $rc) }
  }
}

# 3. Locate the built suites.
function Find-Bin([string]$ts) {
  $p = ''
  try {
    $ea = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
    $p = [string](@(& $cabalExe list-bin ('test:' + $ts) --enable-tests $bd 2>$null) | Select-Object -Last 1)
  } catch { } finally { $ErrorActionPreference = $ea }
  if ($p -and (Test-Path -LiteralPath $p.Trim())) { return $p.Trim() }
  $hit = @(Get-ChildItem -LiteralPath (Join-Path $repo 'dist-newstyle\qc') -Recurse -Filter ($ts + '.exe') -File -ErrorAction SilentlyContinue |
           Where-Object { $_.FullName -match ('\\t\\' + [regex]::Escape($ts) + '\\') } | Sort-Object LastWriteTime -Descending | Select-Object -First 1)
  if ($hit.Count) { return $hit[0].FullName }
  return ''
}
$propsExe = Find-Bin 'properties'
if (-not $propsExe) { Say 'FAIL: properties.exe not found under dist-newstyle\qc (run without -NoBuild)'; exit 3 }

# 4. Runtime: libgcc_s_seh-1.dll for openjp2.dll, staged alone in <OutDir>\runtime.
$rt = Join-Path $OutDir 'runtime'; New-Item -ItemType Directory -Force -Path $rt | Out-Null
$gcc = @((Join-Path $repo 'libgcc_s_seh-1.dll'), $env:OPENGIRL_LIBGCC, 'C:\Program Files\Git\mingw64\bin\libgcc_s_seh-1.dll') |
       Where-Object { $_ -and (Test-Path -LiteralPath $_) } | Select-Object -First 1
if ($gcc) { Copy-Item -LiteralPath $gcc (Join-Path $rt 'libgcc_s_seh-1.dll') -Force }
else { Say 'WARNING: libgcc_s_seh-1.dll not found (set OPENGIRL_LIBGCC); openjp2.dll may fail to load (exit 0xC0000135)' }
$oldPath = $env:PATH
$env:PATH = $rt + ';' + $repo + ';' + $env:PATH

try {
  # 5. Run properties (60 min cap).
  Say ('running ' + $propsExe + ' ...')
  $t = Get-Date
  $xc = Invoke-Logged $propsExe @() 'properties' 3600
  Rec 'properties.rc' $xc
  Say ('properties: exit=' + $xc + ' (' + [int]((Get-Date) - $t).TotalSeconds + ' s)')

  # 6. m31 gate: no args (= ALL), USERDOMAIN = COMPUTERNAME for the child, OPENGIRL_GATE_NEGCTL unset, Idle, 300 s cap.
  $st = ReadState
  if (-not ($suites -contains 'm31-gate-phase01')) { Rec 'm31.result' 'SKIP (no m31-gate-phase01 stanza)' }
  elseif (-not $st.ContainsKey('m31.result')) {
    $gateExe = Find-Bin 'm31-gate-phase01'
    if (-not $gateExe) { Rec 'm31.result' 'BUILD-FAIL (exe not found)' }
    else {
      $udPrev = $env:USERDOMAIN; $negPrev = $env:OPENGIRL_GATE_NEGCTL
      $env:USERDOMAIN = $env:COMPUTERNAME; Remove-Item Env:\OPENGIRL_GATE_NEGCTL -ErrorAction SilentlyContinue
      try { $grc = Invoke-Logged $gateExe @() 'm31_gate' 300 -Idle } finally { $env:USERDOMAIN = $udPrev; if ($null -ne $negPrev) { $env:OPENGIRL_GATE_NEGCTL = $negPrev } }
      $gl = @(ReadLines 'm31_gate.out.txt') + @(ReadLines 'm31_gate.err.txt')
      $gpass = ($grc -eq 0) -and (@($gl | Where-Object { $_ -match '^M31_GATE PASS ' }).Count -gt 0)
      Rec 'm31.result' ($(if ($gpass) { 'PASS' } else { 'FAIL' }) + ' rc=' + $grc)
    }
  }
} finally { $env:PATH = $oldPath }

# 7. Compile-only suites.
if ($SkipCompileOnly) { Rec 'compile.result' ('SKIPPED by -SkipCompileOnly (' + ($others -join ' ') + ')') }
elseif ($NoBuild) { Rec 'compile.result' 'SKIPPED by -NoBuild' }
elseif ($others.Count -eq 0) { Rec 'compile.result' 'none (no other test-suite stanza)' }
else {
  $res = @()
  foreach ($ts in $others) {
    $t = Get-Date
    $rc = Invoke-Logged $cabalExe @('build', $ts, '--enable-tests', $bd) ('build_' + $ts) 0
    $res += ($ts + '=' + $(if ($rc -eq 0) { 'ok' } else { 'FAIL(rc ' + $rc + ')' }) + '(' + [int]((Get-Date) - $t).TotalSeconds + 's)')
  }
  Rec 'compile.result' ($res -join ' ')
}

Write-Verdict
