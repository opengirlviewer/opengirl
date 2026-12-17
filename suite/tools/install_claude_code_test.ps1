# tools/install_claude_code_test.ps1 - selftest: "Install Claude Code" installs ONLY after an explicit yes. PURE ASCII.
# Runs install_claude_code.ps1 -ConsentCheckOnly (asks the real question, never installs) as a child of cmd.exe with
# its input redirected, and checks the exit code: 2 = declined, 0 = yes.
#   NEG  input = NUL (end of file at once)   -> must DECLINE (the 2026-12-16 bug: it installed)
#   NEG  an empty pipe (the parent sends EOF) -> must DECLINE (same bug, the other way a parent can cause it)
#   NEG  an empty line, "n", "no", "maybe"    -> must DECLINE
#   POS  "y", "Yes"                           -> yes (proves the check can tell the difference)
# EXIT: 0 every case as expected; 1 otherwise.
$ErrorActionPreference = 'Stop'
$script = Join-Path $PSScriptRoot 'install_claude_code.ps1'
$child = 'powershell.exe -NoProfile -ExecutionPolicy Bypass -File "' + $script + '" -ConsentCheckOnly'
$cases = @(
  @('NEG input = NUL',  ($child + ' < NUL'), 2),
  @('NEG empty pipe',   ('type NUL | ' + $child), 2),
  @('NEG empty line',   ('echo.| ' + $child), 2),
  @('NEG n',            ('echo n| ' + $child), 2),
  @('NEG no',           ('echo no| ' + $child), 2),
  @('NEG maybe',        ('echo maybe| ' + $child), 2),
  @('POS y',            ('echo y| ' + $child), 0),
  @('POS Yes',          ('echo Yes| ' + $child), 0))
$all = $true
foreach ($c in $cases) {
  & cmd.exe /d /c $c[1] 2>&1 | Out-Null
  $rc = $LASTEXITCODE
  $ok = ($rc -eq $c[2])
  if (-not $ok) { $all = $false }
  Write-Output ($(if ($ok) { 'ok   ' } else { 'FAIL ' }) + $c[0] + ': exit ' + $rc + ' (want ' + $c[2] + ')')
}
if ($all) { Write-Output '[install-consent-test] PASS'; exit 0 } else { Write-Output '[install-consent-test] FAIL'; exit 1 }
