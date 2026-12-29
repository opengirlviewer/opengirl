# tools/record_test.ps1 - selftest: "Record a session" refuses any OpenGirl that is not the OpenSuite record build. PURE ASCII.
# Runs a copy of record.ps1 in a scratch Suite folder (its own .suite\gates.json says Record is live) with a venue name
# that is not one word, so the furthest any case can get is the venue refusal: no viewer starts and no box opens.
#   NEG  development build -> exit 3, "[record] REFUSED: ... development build" (it would record in the clear)
#   NEG  user build        -> exit 3, "[record] REFUSED: ... no recorder"
#   POS  record build      -> exit 3 at the VENUE check, so it got past the build check (proves the check can tell)
#   MECH a copy of record.ps1 with the build check taken out must FAIL the development-build case (proves the NEG
#        cases see the check itself, not some other refusal)
#   POS  the name of a recording: place, day and number, no time of day; a number that one of its files has is not used again
# The three exes are small stand-ins with the markers record.ps1 reads. -DevExe / -CaptureExe / -UserExe add the same
# three cases for real exes (each is read once, about 175 MB). The POS case needs the temp drive to have the 20 GB a
# recording needs (record.ps1 checks free space before the venue name).
# EXIT: 0 every case as expected; 1 otherwise.
param([string]$DevExe = '', [string]$CaptureExe = '', [string]$UserExe = '')
$ErrorActionPreference = 'Stop'
$scratch = Join-Path ([IO.Path]::GetTempPath()) ('opensuite_record_test_' + [Guid]::NewGuid().ToString('N').Substring(0, 8))
$tools = Join-Path $scratch 'tools'
New-Item -ItemType Directory -Force -Path $tools, (Join-Path $scratch '.suite'), (Join-Path $scratch 'exe') | Out-Null
Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'record.ps1'), (Join-Path $PSScriptRoot 'opengirl_env.ps1') -Destination $tools
'{"gates":{"record_supported":true,"record_platform_ok":true}}' | Set-Content -LiteralPath (Join-Path $scratch '.suite\gates.json') -Encoding ASCII
function New-StandIn([string]$name, [string]$body) {
  $p = Join-Path $scratch ('exe\' + $name)
  [IO.File]::WriteAllBytes($p, [Text.Encoding]::ASCII.GetBytes("MZ`0stand-in`0" + $body + "`0end"))
  return $p
}
$exes = @{
  dev     = New-StandIn 'dev.exe'     "dev canary=BG_DEVTOOLS_BUILD`0[NetCap] seal: bodies_sealed="
  capture = New-StandIn 'capture.exe' "capture`0[NetCap] seal: bodies_sealed="
  user    = New-StandIn 'user.exe'    "user`0[BUILD] flavor="
}
# The mock: the build check line replaced by a fixed answer. If the line is not found, the test itself is stale: FAIL.
$real = Join-Path $tools 'record.ps1'
$mock = Join-Path $tools 'record_nocheck.ps1'
$src = [IO.File]::ReadAllText($real)
$line = '$flavor = Get-ExeFlavor $Exe'
$mockOk = $src.Contains($line)
[IO.File]::WriteAllText($mock, $src.Replace($line, '$flavor = ''capture'''))

$want = @{
  dev     = '[record] REFUSED: this OpenGirl is a development build'
  user    = '[record] REFUSED: this OpenGirl has no recorder'
  capture = 'Please use one word'
}
function Invoke-Case([string]$script, [string]$exe) {
  $saved = $env:OPENGIRL_NETCAPTURE_PATH; $env:OPENGIRL_NETCAPTURE_PATH = $null
  try {
    $out = & powershell.exe -NoProfile -ExecutionPolicy Bypass -File $script -Exe $exe -Venue 'not one word' 2>&1 | Out-String
    return @{ Rc = $LASTEXITCODE; Out = $out }
  } finally { $env:OPENGIRL_NETCAPTURE_PATH = $saved }
}
function Test-Case([string]$kind, $r) { return ($r.Rc -eq 3) -and $r.Out.Contains($want[$kind]) }

$all = $true
function Report([bool]$ok, [string]$label, $r) {
  if (-not $ok) { $script:all = $false }
  $first = (($r.Out -split "`r?`n") | Where-Object { $_ } | Select-Object -First 1)
  Write-Output ($(if ($ok) { 'ok   ' } else { 'FAIL ' }) + $label + ': exit ' + $r.Rc + ' | ' + $first)
}
$runs = @(, @('stand-in', $exes))
$realExes = @{}
if ($DevExe) { $realExes.dev = $DevExe }; if ($CaptureExe) { $realExes.capture = $CaptureExe }; if ($UserExe) { $realExes.user = $UserExe }
if ($realExes.Count) { $runs += , @('real', $realExes) }
try {
  foreach ($run in $runs) {
    foreach ($kind in @('dev', 'user', 'capture')) {
      if (-not $run[1].ContainsKey($kind)) { continue }
      $r = Invoke-Case $real $run[1][$kind]
      Report (Test-Case $kind $r) ($(if ($kind -eq 'capture') { 'POS ' } else { 'NEG ' }) + $run[0] + ' ' + $kind) $r
    }
  }
  # MECH: with the check gone, the dev case must no longer be refused as a dev build.
  $r = Invoke-Case $mock $exes.dev
  $mechOk = $mockOk -and -not (Test-Case 'dev' $r)
  Report $mechOk ('MECH no-check mock fails the dev case' + $(if (-not $mockOk) { ' (check line not found: test is stale)' } else { '' })) $r
  # The name: the function is taken out of record.ps1 and asked three times in a folder of its own.
  $fn = [Management.Automation.Language.Parser]::ParseFile($real, [ref]$null, [ref]$null).Find({ param($a) $a -is [Management.Automation.Language.FunctionDefinitionAst] -and $a.Name -eq 'Get-RecordingPath' }, $true)
  $names = @()
  if ($fn) {
    . ([ScriptBlock]::Create($fn.Extent.Text))
    $dir = Join-Path $scratch 'captures [1]'
    [void][IO.Directory]::CreateDirectory($dir)
    foreach ($left in @('club_20260102_1.nrpcap', 'club_20260102_2.nrpcap.idx', '')) {
      $names += Split-Path -Leaf (Get-RecordingPath $dir 'club' '20260102')
      if ($left) { [IO.File]::WriteAllText((Join-Path $dir $left), 'x') }
    }
  }
  $used = $src.Contains('$cap = Get-RecordingPath $capDir $Venue ([DateTime]::UtcNow.ToString(''yyyyMMdd'', [Globalization.CultureInfo]::InvariantCulture))')
  Report ($used -and ($names -join ' ') -eq 'club_20260102_1.nrpcap club_20260102_2.nrpcap club_20260102_3.nrpcap') 'POS the name of a recording has no time of day' @{ Rc = 0; Out = ($names -join ' ') }
} finally {
  # Delete only the folder this run made: under the temp folder, with this test's own name.
  $tmpRoot = [IO.Path]::GetTempPath().TrimEnd('\')
  if ((Split-Path -Parent $scratch) -eq $tmpRoot -and (Split-Path -Leaf $scratch) -match '^opensuite_record_test_[0-9a-f]{8}$') {
    Remove-Item -LiteralPath $scratch -Recurse -Force -ErrorAction SilentlyContinue
  }
}
if ($all) { Write-Output '[record-test] PASS'; exit 0 } else { Write-Output '[record-test] FAIL'; exit 1 }
