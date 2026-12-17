# tools/install_claude_code.ps1 - "Install Claude Code": the big button's action when claude is not on PATH.
# PURE ASCII.
# Runs ANTHROPIC'S OWN Windows installer, in this visible window, only after the person says yes. The Suite bundles no
# copy of Claude Code, downloads nothing itself and stores nothing: the official command installs Claude Code into the
# person's own profile. Afterwards: re-gate the Suite, then open Claude Code over the menu's strip for their own sign-in.
# The command, per code.claude.com/docs/en/setup (checked 2026-12-13): PowerShell  irm https://claude.ai/install.ps1 | iex
# -Command <name>: passed on to open_claude_code.ps1 (which checks the name), so Claude Code starts with /<name> once
#   installed (the newcomer button runs this with -Command start-here when claude is missing).
# EXIT: 0 installed (or already there) and started; 1 the installer failed or claude is still not found; 2 declined;
#   after the install (or when Claude Code was already installed), open_claude_code.ps1's own non-zero code is passed
#   on (3 = claude not found by the launcher: restart the Suite; 4 = refused command name).
# -ConsentCheckOnly: the selftest's switch (install_claude_code_test.ps1). Skips the "already installed" look, asks
#   the same question, and exits 2 (declined) or 0 (yes) WITHOUT running the installer or opening anything.
param([string]$WinRect = '', [int]$ReserveBottom = 0, [string]$Command = '', [switch]$ConsentCheckOnly)
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
$official = 'irm https://claude.ai/install.ps1 | iex'
function Say([string]$m) { Write-Output ('[install] ' + $m) }
# Resolve-Claude (find_claude.ps1): an installer adds to the USER PATH in the registry, and this console still has the
# old PATH, so it also re-reads the registry and looks in the installer's own folder.
. (Join-Path $PSScriptRoot 'find_claude.ps1')
function Find-Claude { return (Resolve-Claude) }
function Open-Claude {
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Join-Path $root 'start.ps1') -Gates | Out-Null
  $argv = @('-NoProfile', '-ExecutionPolicy', 'Bypass', '-File', (Join-Path $PSScriptRoot 'open_claude_code.ps1'))
  if ($WinRect) { $argv += @('-WinRect', $WinRect) }
  if ($ReserveBottom -gt 0) { $argv += @('-ReserveBottom', [string]$ReserveBottom) }
  if ($Command) { $argv += @('-Command', $Command) }
  & powershell.exe @argv | Out-Host   # shown, not returned: the function's only output is the exit code
  return $LASTEXITCODE
}

$have = $(if ($ConsentCheckOnly) { '' } else { Find-Claude })
if ($have) { Say ('Claude Code is already installed (' + $have + '). Opening it.'); exit (Open-Claude) }

Write-Output ''
Write-Output 'Install Claude Code, with Anthropic''s own installer.'
Write-Output ''
Write-Output '  This window will run:'
Write-Output ('    ' + $official)
Write-Output ''
Write-Output '  Needs a paid Claude plan or an Anthropic Console account.'
Write-Output '  Optional: Git for Windows lets Claude Code use Bash; without it, Claude Code uses PowerShell.'
Write-Output ''
$yes = Read-Host 'Install now? (Y/N)'
# An EXPLICIT yes is required. With no console input (a pipe at end of file) Read-Host returns nothing, and
# "nothing -notmatch" is also nothing, i.e. false: the old test fell through and installed with no answer.
if (-not (($yes -is [string]) -and ($yes -match '^\s*[Yy]'))) { Say 'Not installed. You can run the command above yourself at any time.'; if (-not $ConsentCheckOnly) { Start-Sleep -Seconds 5 }; exit 2 }
if ($ConsentCheckOnly) { Say 'consent given (check only: nothing installed)'; exit 0 }

$ea = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
try { & powershell.exe -NoProfile -ExecutionPolicy Bypass -Command $official; $rc = $LASTEXITCODE } finally { $ErrorActionPreference = $ea }
$have = Find-Claude
if (-not $have) {
  Say ('The installer finished (exit ' + $rc + '), but claude is still not found. Open a new PowerShell window, run')
  Say ('  ' + $official)
  Say 'there, then press Refresh in the Suite menu.'
  Start-Sleep -Seconds 20
  exit 1
}
Say ('Installed: ' + $have + '. Opening Claude Code; sign in with your own account when it asks.')
$orc = Open-Claude
Start-Sleep -Seconds 5
exit $orc
