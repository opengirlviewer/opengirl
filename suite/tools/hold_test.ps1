# tools/hold_test.ps1 - selftest: a Suite script waits for a person ONLY when it is given -Hold. PURE ASCII.
# Every script here is also run by tools and test runs that nobody watches. Each case starts the script three ways:
#   closed   stdin is empty          (a scheduled task, a pipe that has ended)
#   open     stdin is open but silent (an unattended caller): a script that waits here waits for ever
#   -Hold    stdin open and silent: it must still be waiting after 6 s, and end with the SAME exit code after Enter
# and checks the exit code. Cases: start.ps1 (no lock file; and a clone whose download fails), run_tests.ps1 (nothing to run; and a stand-in gate that
# passes), record.ps1, play.ps1 (no gates yet), replay.ps1 (no such capture; -Replay names it, else tools\replay.ps1).
# No viewer starts; everything runs in a scratch folder. EXIT: 0 every case as expected; 1 otherwise.
param([string]$Replay = '')
$ErrorActionPreference = 'Stop'
$suite = Split-Path -Parent $PSScriptRoot
if (-not $Replay) { foreach ($c in @((Join-Path $PSScriptRoot 'replay.ps1'), (Join-Path $suite '..\tools\replay.ps1'))) { if (Test-Path -LiteralPath $c -PathType Leaf) { $Replay = (Resolve-Path -LiteralPath $c).Path; break } } }
$script:fail = 0
function Check([string]$name, [bool]$ok) { if (-not $ok) { $script:fail++ }; Write-Output ('{0} {1}' -f $(if ($ok) { 'ok  ' } else { 'FAIL' }), $name) }
$scratch = Join-Path ([IO.Path]::GetTempPath()) ('opensuite_hold_test_' + [Guid]::NewGuid().ToString('N').Substring(0, 8))
New-Item -ItemType Directory -Force -Path (Join-Path $scratch 'tools'), (Join-Path $scratch 'pass\tools'), (Join-Path $scratch 'pass\qc') | Out-Null
Copy-Item -LiteralPath (Join-Path $suite 'start.ps1') -Destination $scratch
foreach ($n in 'run_tests.ps1', 'record.ps1', 'play.ps1', 'opengirl_env.ps1', 'find_claude.ps1') { Copy-Item -LiteralPath (Join-Path $PSScriptRoot $n) -Destination (Join-Path $scratch 'tools') }
Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'run_tests.ps1') -Destination (Join-Path $scratch 'pass\tools')
Set-Content -LiteralPath (Join-Path $scratch 'pass\qc\properties.exe') -Value 'stand-in' -Encoding ASCII
Set-Content -LiteralPath (Join-Path $scratch 'pass\qc\qc_local.ps1') -Value 'exit 0' -Encoding ASCII
$cl = Join-Path $scratch 'clone'; New-Item -ItemType Directory -Force -Path (Join-Path $cl 'tools'), (Join-Path $cl 'opengirl'), (Join-Path $cl '.venv\Scripts') | Out-Null
Copy-Item -LiteralPath (Join-Path $suite 'start.ps1'), (Join-Path $suite 'suite_menu.json') -Destination $cl; Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'find_claude.ps1') -Destination (Join-Path $cl 'tools')
foreach ($n in 'opengirl\opengirlH.cabal', '.venv\Scripts\python.exe') { Set-Content -LiteralPath (Join-Path $cl $n) -Value 'stand-in' -Encoding ASCII }
Set-Content -LiteralPath (Join-Path $cl 'opengirl.lock') -Encoding ASCII -Value '{"repo":"none","tag":"v0","sha":"x","release_base":"http://127.0.0.1:9","assets":{"none.zip":"00"},"features":{}}'
if ($Replay) { Copy-Item -LiteralPath $Replay -Destination (Join-Path $scratch 'tools\replay.ps1') }

# Returns 'exit N' or 'waiting' (still running after $sec seconds); with $enter it then sends Enter and returns the end.
function Invoke-Case([string]$file, [string]$argLine, [bool]$closeStdin, [int]$sec, [bool]$enter = $false) {
  $psi = New-Object Diagnostics.ProcessStartInfo
  $psi.FileName = Join-Path $env:SystemRoot 'System32\WindowsPowerShell\v1.0\powershell.exe'
  $psi.Arguments = '-NoProfile -ExecutionPolicy Bypass -File "' + $file + '" ' + $argLine
  $psi.UseShellExecute = $false; $psi.CreateNoWindow = $true; $psi.RedirectStandardInput = $true; $psi.RedirectStandardOutput = $true
  $p = [Diagnostics.Process]::Start($psi); $null = $p.StandardOutput.ReadToEndAsync()
  if ($closeStdin) { $p.StandardInput.Close() }
  if ($p.WaitForExit($sec * 1000)) { return ('exit ' + $p.ExitCode) }
  if (-not $enter) { $p.Kill(); return 'waiting' }
  $p.StandardInput.WriteLine('')
  if ($p.WaitForExit(20000)) { return ('waited, exit ' + $p.ExitCode) }
  $p.Kill(); return 'waiting after Enter'
}
$cases = @(
  @('start.ps1, no lock file', 'start.ps1', '', 3),
  @('run_tests.ps1, nothing to run', 'tools\run_tests.ps1', '-Mode auto', 3),
  @('record.ps1, not checked yet', 'tools\record.ps1', '-Exe none.exe', 3)
)
if ($Replay) { $cases += , @('replay.ps1, no such capture', 'tools\replay.ps1', '-Capture none.nrpcap', 3) } else { Check 'replay.ps1 was found' $false }
try {
  foreach ($c in $cases) {
    $f = Join-Path $scratch $c[1]
    $r = Invoke-Case $f $c[2] $true 60;                    Check ($c[0] + ': stdin closed -> ' + $r) ($r -eq ('exit ' + $c[3]))
    $r = Invoke-Case $f $c[2] $false 60;                   Check ($c[0] + ': unattended -> ' + $r) ($r -eq ('exit ' + $c[3]))
    $r = Invoke-Case $f ($c[2] + ' -Hold') $true 60;       Check ($c[0] + ': -Hold, stdin closed -> ' + $r) ($r -eq ('exit ' + $c[3]))
    $r = Invoke-Case $f ($c[2] + ' -Hold') $false 6 $true; Check ($c[0] + ': -Hold -> ' + $r) ($r -eq ('waited, exit ' + $c[3]))
  }
  $f = Join-Path $cl 'start.ps1'
  $r = Invoke-Case $f '' $false 60;                        Check ('start.ps1, a clone whose download fails: unattended -> ' + $r) ($r -eq 'exit 3')
  $r = Invoke-Case $f '-Hold' $false 25 $true;             Check ('start.ps1, a clone whose download fails: -Hold shows the console menu -> ' + $r) ($r -eq 'waited, exit 0')
  $r = Invoke-Case (Join-Path $scratch 'tools\play.ps1') '-Which pinned' $false 60; Check ('play.ps1, no exe: unattended -> ' + $r) ($r -eq 'exit 3')
  $f = Join-Path $scratch 'pass\tools\run_tests.ps1'
  $r = Invoke-Case $f '-Mode prebuilt' $false 12;          Check ('run_tests.ps1, PASS: unattended -> ' + $r) ($r -eq 'exit 0')
  $r = Invoke-Case $f '-Mode prebuilt -NoPause' $false 12; Check ('run_tests.ps1, PASS: -NoPause -> ' + $r) ($r -eq 'exit 0')
  $r = Invoke-Case $f '-Mode prebuilt -Hold' $false 40;    Check ('run_tests.ps1, PASS: -Hold closes by itself -> ' + $r) ($r -eq 'exit 0')
  # The menu names -Hold on every console row that can stop with a message, and nothing else does.
  $menu = [IO.File]::ReadAllText((Join-Path $suite 'suite_menu.json')) | ConvertFrom-Json
  $rows = @(foreach ($s in $menu.sections) { @($s.rows) } ) | Where-Object { $_.action -and @('tools/replay.ps1', 'tools/record.ps1', 'tools/run_tests.ps1') -contains $_.action.script }
  Check ('suite_menu.json: ' + @($rows).Count + ' rows run replay, record or the tests, each with -Hold') (@($rows).Count -ge 3 -and -not @($rows | Where-Object { @($_.action.args) -notcontains '-Hold' }).Count)
} finally { if ((Split-Path -Leaf $scratch) -like 'opensuite_hold_test_*') { Remove-Item -Recurse -Force -LiteralPath $scratch } }
if ($script:fail) { Write-Output ('FAIL (' + $script:fail + ')'); exit 1 }
Write-Output 'PASS'; exit 0
