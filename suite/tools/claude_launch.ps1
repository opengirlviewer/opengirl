# tools/claude_launch.ps1 - the ONE place the Suite builds a Claude Code command line. PURE ASCII.
# open_claude_code.ps1 runs this inside the terminal window it opens; it prints the exact command, then runs it, so
# the person sees what starts. The person's OWN Claude Code install and sign-in; the Suite passes nothing secret.
#
#   --permission-mode auto   Claude Code's AUTO mode (the project's choice: users get the safe alternative to skipping
#       permissions). Anthropic's page https://code.claude.com/docs/en/permission-modes : "A separate classifier model
#       reviews actions before they run and blocks the ones it judges risky"; "Plan: All plans"; where it is not
#       available "Claude Code starts the session in Manual instead". NEVER --dangerously-skip-permissions or
#       bypassPermissions: this script refuses to build either.
#   --settings tools\claude_session_settings.json   approves the Suite's OWN tool server (opensuite, from .mcp.json)
#       for the sessions the Suite opens. Project servers do not load by themselves: Anthropic's MCP page
#       (https://code.claude.com/docs/en/mcp) shows them as "Pending approval" until approved, and counts approvals
#       from "settings passed with --settings". The person still answers the folder-trust question.
#   --remote-control <name>  ON by default, see -RemoteControl below.
#   /<command>               a shipped Suite command, last.
#
# -Command <name>: ^[a-z0-9-]{1,40}$ AND .claude\skills\<name>\SKILL.md under the Suite root, else refused (exit 4).
# -RemoteControl auto|on|off (default auto): auto = on unless .suite\settings.json has "remote_control": false (the
#   menu toggle / start.ps1 -Text write it) or ANTHROPIC_API_KEY is set (Remote Control does not take API keys). The
#   name is ALWAYS passed: the flag's value is optional (`--remote-control [name]`), so a bare flag followed by
#   /<command> would take the command as the session name.
#   An install that does not know --remote-control (its --help does not list it) would refuse to start: then the flag
#   is left out and the window says so.
# -DryRun: print the command and exit 0 without running it (tests).
# -Docked: started by the Suite's docked terminal (tools\dock_terminal.ps1), which stays open afterwards and takes the
#   buttons' commands itself: no .suite\claude_session.json, no "Press Enter" stop.
# LOG: one line per start and per exit in .suite\suite_scripts.log (the command line built here, the exit code).
#   Nothing Claude Code prints or reads is logged.
# EXIT: Claude Code's own exit code; 3 Claude Code not found (see find_claude.ps1); 4 refused command name.
param([string]$Command = '', [ValidateSet('auto', 'on', 'off')][string]$RemoteControl = 'auto', [switch]$DryRun,
      [switch]$Docked)
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
function Write-SuiteLog([string]$m) {
  try { [IO.File]::AppendAllText((Join-Path $root '.suite\suite_scripts.log'), ((Get-Date).ToString('s') + ' [claude_launch] ' + $m + "`r`n")) } catch { }
}
# A window of its own closes when this script ends: keep a failure readable until the person has seen it.
function Stop-Here([int]$code) {
  if (-not $Docked -and -not $DryRun -and $code -ne 0) {
    Write-Output ''
    Write-Output ('Claude Code ended with exit code ' + $code + '.')
    try { [void](Read-Host 'Press Enter to close') } catch { }
  }
  exit $code
}
# Resolve-Claude (find_claude.ps1): the docked terminal keeps the PATH the Suite had when it started, which can be
# older than the install.
. (Join-Path $PSScriptRoot 'find_claude.ps1')
$claudeExe = Resolve-Claude
if (-not $claudeExe) {
  Write-Output 'Claude Code is not installed, or this Suite cannot see it yet. If you just installed it, restart the Suite.'
  Write-Output 'To install it, in PowerShell run:  irm https://claude.ai/install.ps1 | iex'
  Write-SuiteLog 'claude not found (PATH, registry PATH, installer folder): exit 3'
  Stop-Here 3
}
$claude = [pscustomobject]@{ Source = $claudeExe }   # the rest of this script reads only .Source
if ($Command -and ($Command -cnotmatch '^[a-z0-9-]{1,40}$' -or
    -not (Test-Path -LiteralPath (Join-Path $root ('.claude\skills\' + $Command + '\SKILL.md')) -PathType Leaf))) {
  Write-Output ('REFUSED: "' + $Command + '" is not a Suite command (see AGENTS.md).')
  exit 4
}
$rcOn = ($RemoteControl -ne 'off')
if ($RemoteControl -eq 'auto') {
  try {
    $set = Get-Content -Raw -LiteralPath (Join-Path $root '.suite\settings.json') -ErrorAction Stop | ConvertFrom-Json
    if ($set.remote_control -eq $false) { $rcOn = $false }
  } catch { }
  if ($env:ANTHROPIC_API_KEY) { $rcOn = $false }
}

# An install older than auto mode rejects the value and would not start: then omit the flag (= Manual, asks first).
$help = ''
$ea = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
try { $help = (& $claude.Source --help 2>&1 | Out-String) } catch { } finally { $ErrorActionPreference = $ea }
$hasAuto = ($help -match '--permission-mode[\s\S]{0,200}"auto"')
# The same for Remote Control: an install whose --help does not list the flag would stop at "unknown option".
$hasRc = ($help -match '--remote-control(?![-\w])')
$rcWanted = $rcOn
if ($rcOn -and -not $hasRc) { $rcOn = $false }
$argv = @()
if ($hasAuto) { $argv += @('--permission-mode', 'auto') }
$argv += @('--settings', (Join-Path $root 'tools\claude_session_settings.json'))
# session name as the Claude app lists it: [A-Za-z0-9-] only
if ($rcOn) { $argv += @('--remote-control', $(if ($Command) { 'OpenSuite-' + $Command } else { 'OpenSuite' })) }
if ($Command) { $argv += ('/' + $Command) }
if (@($argv | Where-Object { $_ -match 'dangerously|bypassPermissions' }).Count) { Write-Output 'REFUSED: unsafe permission flag'; exit 4 }

Set-Location -LiteralPath $root
$shown = @($argv | ForEach-Object { if ($_ -match '\s') { '"' + $_ + '"' } else { $_ } }) -join ' '
Write-Output ('OpenSuite starts:  claude ' + $shown)
if ($hasAuto) { Write-Output '  auto = Claude Code checks each action and blocks risky ones (Shift+Tab changes the mode).' }
else { Write-Output '  This Claude Code is older than auto mode, so it asks before each action. To update it: claude update' }
if ($rcOn) { Write-Output '  Remote Control is on: type /rc for the link and QR code to open this session on your phone.' }
elseif ($rcWanted) { Write-Output '  Remote Control is left out: this Claude Code does not have it yet. To update it: claude update' }
else { Write-Output '  Remote Control is off (the Suite menu turns it back on).' }
Write-Output ''
Write-SuiteLog ($(if ($DryRun) { 'dry run: ' } else { 'start: ' }) + $claude.Source + ' ' + $shown + ' (docked=' + [bool]$Docked + ' auto=' + $hasAuto + ' rc_listed=' + $hasRc + ')')
if ($DryRun) { exit 0 }
# Tell the Suite window that a Claude Code window it opened is running, and how to
# bring it to the front. .suite\claude_session.json = {pid, started_utc, console_hwnd, top_hwnd, command}, written
# (tmp + rename) just before claude starts and removed when it exits. A file left behind by a crash is harmless: the
# reader trusts it only while process <pid> is alive AND started at <started_utc> (pid reuse).
$sess = Join-Path $root '.suite\claude_session.json'
if (-not $Docked) { try {
  Add-Type -Namespace BgSuite -Name Con -MemberDefinition ('[DllImport("kernel32.dll")] public static extern System.IntPtr GetConsoleWindow();' +
    ' [DllImport("user32.dll")] public static extern System.IntPtr GetAncestor(System.IntPtr h, uint f);')
  $cw = [BgSuite.Con]::GetConsoleWindow()
  $top = [BgSuite.Con]::GetAncestor($cw, 3)   # GA_ROOTOWNER: the Windows Terminal window; the console itself in conhost
  $j = [ordered]@{ pid = $PID; started_utc = (Get-Process -Id $PID).StartTime.ToUniversalTime().ToString('yyyy-MM-ddTHH:mm:ssZ')
                   console_hwnd = $cw.ToInt64(); top_hwnd = $top.ToInt64(); command = $Command }
  New-Item -ItemType Directory -Force -Path (Split-Path -Parent $sess) | Out-Null
  [IO.File]::WriteAllText($sess + '.tmp', ($j | ConvertTo-Json -Compress), (New-Object Text.UTF8Encoding($false)))
  Move-Item -Force -LiteralPath ($sess + '.tmp') -Destination $sess
} catch { } }   # Claude Code still starts without the file; the menu then just cannot focus this window
$rc = 0
try { & $claude.Source @argv; $rc = $LASTEXITCODE }
catch { $rc = 1; Write-Output ('Claude Code did not start: ' + $_.Exception.Message) }
finally {
  try { if ((Get-Content -Raw -LiteralPath $sess -ErrorAction Stop | ConvertFrom-Json).pid -eq $PID) { Remove-Item -Force -LiteralPath $sess } } catch { }
  Write-SuiteLog ('exit=' + $rc)
}
Stop-Here $rc
