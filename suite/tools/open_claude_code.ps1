# tools/open_claude_code.ps1 - "Open Claude Code" (OpenSuite menu: the big button under the picture, and every
# Claude-command row). PURE ASCII. Runs tools\claude_launch.ps1 in the Suite's terminal, which prints the exact Claude
# Code command line (auto permission mode, the Suite's tool server, Remote Control) and then runs it.
# The person's OWN Claude Code install and sign-in; the Suite passes nothing secret and reads nothing from the terminal.
# LOG: one line per press in .suite\suite_scripts.log (the route taken and the command name), nothing else.
# ROUTE 1, the docked terminal (tools\dock_terminal.ps1): the console that sits in the menu's bottom strip. No Claude
#   Code running there: it starts, with /<command> as its first prompt. Already running: /<command> + Enter is typed
#   into that session. Off with "docked_terminal": false in .suite\settings.json.
# ROUTE 2, a window of its own (when route 1 is off or could not dock), placed over the menu's reserved bottom strip:
#   -WinRect "x,y,w,h"  the menu window's client rect in screen pixels; -ReserveBottom <px> the strip height.
#   Windows Terminal: wt -w new [--pos X,Y --size C,R] -d <suiteRoot> powershell ... claude_launch.ps1  (always a NEW
#   window, never a tab in one that is open; --pos only on-screen, never negative; C,R = strip / cell size, cell
#   ~9x19 px at 100% scaling, override with OPENGIRL_SUITE_CELL="w,h"). Without wt: a PowerShell console window, moved
#   into the strip with MoveWindow. No rect given: opened wherever Windows puts it.
# -Command <name>: run the Suite command /<name> as the first prompt; refused (exit 4) here,
#   before any window opens, unless it is ^[a-z0-9-]{1,40}$ AND a shipped skill (.claude\skills\<name>\SKILL.md).
# -RemoteControl auto|on|off: passed to claude_launch.ps1 (default auto = the menu toggle's setting, ON by default).
# EXIT: 0 started, 3 Claude Code not installed, 4 refused command name.
param([string]$WinRect = '', [int]$ReserveBottom = 0, [string]$Command = '',
      [ValidateSet('auto', 'on', 'off')][string]$RemoteControl = 'auto', [switch]$FromMenu)
# -FromMenu (the menu passes it): this script was given a console window of its own, because the menu cannot start a
# script without one (a console-less PowerShell exits 0 and runs nothing: found 12-15 on the real exe). Hide it at once.
if ($FromMenu) {
  try {
    Add-Type -Namespace OpenSuite -Name Con -MemberDefinition '[DllImport("kernel32.dll")] public static extern IntPtr GetConsoleWindow(); [DllImport("user32.dll")] public static extern bool ShowWindow(IntPtr h, int c); [DllImport("user32.dll", CharSet = CharSet.Unicode)] public static extern IntPtr FindWindowW(string cls, string title);'
    $conWin = [OpenSuite.Con]::GetConsoleWindow()
    [void][OpenSuite.Con]::ShowWindow($conWin, 0)
    # Windows Terminal as the default terminal (Windows 11): the console sits in a terminal window of another process.
    # Give this console a title nobody else has, find the Windows Terminal window with that title, hide it.
    $conTitle = 'opensuite-row-' + [guid]::NewGuid().ToString('N')
    $Host.UI.RawUI.WindowTitle = $conTitle
    for ($i = 0; $i -lt 40; $i++) {
      $hostWin = [OpenSuite.Con]::FindWindowW('CASCADIA_HOSTING_WINDOW_CLASS', $conTitle)
      if ($hostWin -ne [IntPtr]::Zero) { [void][OpenSuite.Con]::ShowWindow($hostWin, 0); break }
      Start-Sleep -Milliseconds 25
    }
  } catch { }
}
. (Join-Path $PSScriptRoot 'opengirl_env.ps1')   # [NAME-SCRUB] pre-rename setting names still read
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
function Write-SuiteLog([string]$m) {
  try { [IO.File]::AppendAllText((Join-Path $root '.suite\suite_scripts.log'), ((Get-Date).ToString('s') + ' [open_claude_code] ' + $m + "`r`n")) } catch { }
}
if (-not (Get-Command claude -ErrorAction SilentlyContinue)) {
  Write-Output 'Claude Code is not installed. In PowerShell run:  irm https://claude.ai/install.ps1 | iex'
  Write-SuiteLog ('command="' + $Command + '": claude is not on PATH, exit 3')
  exit 3
}
if ($Command -and ($Command -cnotmatch '^[a-z0-9-]{1,40}$' -or
    -not (Test-Path -LiteralPath (Join-Path $root ('.claude\skills\' + $Command + '\SKILL.md')) -PathType Leaf))) {
  Write-Output ('REFUSED: "' + $Command + '" is not a Suite command (see AGENTS.md).')
  Write-SuiteLog 'refused command name, exit 4'
  exit 4
}
# Route 1: the docked terminal. In-process, so that this process (started by the menu the person just clicked) is the
# one that hands the keyboard to the terminal. Its "exit" ends only that script.
$dock = 6
try { & (Join-Path $PSScriptRoot 'dock_terminal.ps1') -Run -Command $Command -RemoteControl $RemoteControl | Out-Null; $dock = $LASTEXITCODE }
catch { Write-SuiteLog ('docked terminal error: ' + $_.Exception.Message) }
if ($dock -eq 0) { Write-SuiteLog ('command="' + $Command + '" route=docked'); exit 0 }
# the launcher's argv: every value is a fixed word, a checked command name, or the Suite's own path (quoted)
$launch = @('-NoProfile', '-ExecutionPolicy', 'Bypass', '-File', ('"' + (Join-Path $PSScriptRoot 'claude_launch.ps1') + '"'),
            '-RemoteControl', $RemoteControl)
if ($Command) { $launch += @('-Command', $Command) }
$ps = Join-Path $env:SystemRoot 'System32\WindowsPowerShell\v1.0\powershell.exe'

$place = $null
if ($WinRect -match '^\s*(-?\d+),(-?\d+),(\d+),(\d+)\s*$' -and $ReserveBottom -gt 0) {
  $x = [int]$Matches[1]; $y = [int]$Matches[2]; $w = [int]$Matches[3]; $h = [int]$Matches[4]
  $sh = [Math]::Min($ReserveBottom, $h)
  $place = @{ X = $x; Y = $y + $h - $sh; W = $w; H = $sh }
}

$wt = Get-Command wt -ErrorAction SilentlyContinue
if ($wt) {
  # -w new: a window of its own. Without it Windows Terminal may add a tab to a window that is already open (its
  # "new instance behaviour" setting), and --pos / --size then do nothing.
  $a = @('-w', 'new')
  if ($place) {
    $cw = 9; $ch = 19
    if ($env:OPENGIRL_SUITE_CELL -match '^(\d+),(\d+)$') { $cw = [int]$Matches[1]; $ch = [int]$Matches[2] }
    $cols = [Math]::Max(40, [int]($place.W / $cw)); $rows = [Math]::Max(8, [int]($place.H / $ch) - 2)
    # A negative coordinate (a monitor left of or above the main one) reads as an option to wt: then no --pos.
    if ($place.X -ge 0 -and $place.Y -ge 0) { $a += @('--pos', ('' + $place.X + ',' + $place.Y)) }
    $a += @('--size', ('' + $cols + ',' + $rows))
  }
  $a += @('-d', ('"' + $root + '"'), ('"' + $ps + '"')) + $launch
  Write-SuiteLog ('command="' + $Command + '" route=wt (docked exit ' + $dock + '): ' + $wt.Source + ' ' + ($a -join ' '))
  Start-Process -FilePath $wt.Source -ArgumentList $a
  exit 0
}

Write-SuiteLog ('command="' + $Command + '" route=console window (docked exit ' + $dock + '): ' + $ps + ' ' + ($launch -join ' '))
$p = Start-Process -FilePath $ps -WorkingDirectory $root -ArgumentList $launch -PassThru
if ($place) {
  Add-Type -Namespace BgSuite -Name Win -MemberDefinition '[DllImport("user32.dll")] public static extern bool MoveWindow(System.IntPtr h, int x, int y, int w, int hh, bool r);'
  for ($i = 0; $i -lt 50; $i++) {
    Start-Sleep -Milliseconds 100
    $p.Refresh()
    if ($p.MainWindowHandle -ne [IntPtr]::Zero) { [void][BgSuite.Win]::MoveWindow($p.MainWindowHandle, $place.X, $place.Y, $place.W, $place.H, $true); break }
  }
}
exit 0
