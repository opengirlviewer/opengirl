# tools/run_tests.ps1 - "Run tests" (OpenSuite menu; the MCP tool suite_run_tests). PURE ASCII.
#
# MODE (auto):
#   SOURCE    the checkout (opengirl\, or the clone this Suite sits in; .suite\gates.json names it) has its engine
#             built (the three files qc_local needs: sl-engine-dll.dll, openjp2.dll and
#             engine\build-oa1-channel\libsl-engine-dll.dll.a) and GHC 9.12.2 + cabal are on PATH:
#             <checkout>\tools\qc_local.ps1, the
#             full gate (builds the suites, runs properties + the m31 gate, compiles every other suite; the first run
#             builds everything and is long).
#   PREBUILT  otherwise, when qc\properties.exe exists (the installed Suite): qc\qc_local.ps1 -PrebuiltDir qc, the
#             pinned tag's own properties suite on this machine, against runtime\'s DLLs. The m31 gate scans source,
#             so it is reported SKIP; the summary says mode=prebuilt.
#   -Mode source|prebuilt forces one.
# OUT: runs\tests\<yyyyMMdd-HHmmss>\ ; line 1 of its qc_summary.txt is the verdict.
# EXIT (qc_local's, passed through): 0 PASS, 1 FAIL, 2 INCOMPLETE, 3 setup problem, 4 another measurement holds this
# machine. -NoPause skips the closing 15 s pause (the MCP server passes it: no one watches that console).
param([ValidateSet('auto', 'source', 'prebuilt')][string]$Mode = 'auto', [switch]$NoPause)
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
# The checkout: .suite\gates.json paths.workspaceRoot (start.ps1 writes it: opengirl\, or the OpenGirl clone this
# Suite folder sits in), else opengirl\.
$work = Join-Path $root 'opengirl'
try {
  $w = [string]((Get-Content -Raw -LiteralPath (Join-Path $root '.suite\gates.json') | ConvertFrom-Json).paths.workspaceRoot)
  if ($w -and (Test-Path -LiteralPath (Join-Path $w 'opengirlH.cabal') -PathType Leaf)) { $work = $w }
} catch { }
$srcQc = Join-Path $work 'tools\qc_local.ps1'
$preDir = Join-Path $root 'qc'
$preQc = Join-Path $preDir 'qc_local.ps1'

function Test-Toolchain {
  $ghc = Get-Command ghc -ErrorAction SilentlyContinue
  if (-not $ghc -or -not (Get-Command cabal -ErrorAction SilentlyContinue)) { return $false }
  try { return (([string](& $ghc.Source --numeric-version)).Trim() -eq '9.12.2') } catch { return $false }
}

# The engine build qc_local's source mode needs (its preconditions; without them it stops with exit 3). A toolchain
# on PATH with no engine build is the prebuilt case, not the source case.
function Test-EngineBuild {
  foreach ($f in @('sl-engine-dll.dll', 'openjp2.dll', 'engine\build-oa1-channel\libsl-engine-dll.dll.a')) {
    if (-not (Test-Path -LiteralPath (Join-Path $work $f) -PathType Leaf)) { return $false }
  }
  return $true
}

# $Mode is a ValidateSet parameter: it cannot hold '' (assigning it is a terminating error). The choice is $pick.
$pick = $Mode
if ($pick -eq 'auto') {
  $pick = ''
  if ((Test-Path -LiteralPath $srcQc) -and (Test-EngineBuild) -and (Test-Toolchain)) { $pick = 'source' }
  elseif (Test-Path -LiteralPath (Join-Path $preDir 'properties.exe') -PathType Leaf) { $pick = 'prebuilt' }
}
$rc = 3
if (-not $pick) {
  Write-Output '[run-tests] Nothing to run: no OpenGirl checkout with its engine built and its toolchain, and no prebuilt tests in qc\. See AGENTS.md.'
} else {
  $script = $(if ($pick -eq 'source') { $srcQc } else { $preQc })
  if (-not (Test-Path -LiteralPath $script -PathType Leaf)) {
    Write-Output ('[run-tests] ' + $pick + ' mode needs ' + $script + ', which is missing.')
  } else {
    $out = Join-Path $root ('runs\tests\' + (Get-Date -Format 'yyyyMMdd-HHmmss'))
    New-Item -ItemType Directory -Force -Path $out | Out-Null
    $argv = @('-NoProfile', '-ExecutionPolicy', 'Bypass', '-File', $script, '-OutDir', $out)
    if ($pick -eq 'prebuilt') { $argv += @('-PrebuiltDir', $preDir, '-RuntimeDir', (Join-Path $root 'runtime')) }
    Write-Output ('[run-tests] mode=' + $pick + '; results in ' + $out)
    & powershell.exe @argv
    $rc = $LASTEXITCODE
  }
}
Write-Output ''
Write-Output ('[run-tests] exit ' + $rc + ' (0 PASS, 1 FAIL, 2 INCOMPLETE, 3 setup problem, 4 another measurement holds this machine)')
if (-not $NoPause) { Write-Output 'This window closes in 15 s.'; Start-Sleep -Seconds 15 }
exit $rc
