# tools/dock_terminal.ps1 - the Suite's DOCKED terminal: one console window that sits in the menu's bottom strip and
# runs Claude Code there. PURE ASCII.
#
# start.ps1 starts it with the menu; tools\open_claude_code.ps1 (every Claude button) hands it the button's command.
# The person's OWN Claude Code install and sign-in. Nothing secret passes through here, and nothing the terminal shows
# is read or logged: .suite\suite_scripts.log gets one line per request (command name, route, exit code).
#
# SHAPE
#   - An explicit conhost.exe window (never Windows Terminal: its window cannot be placed like this), started hidden,
#     then made borderless, OWNED by the Suite window and moved over the strip. The strip is the same one the menu
#     reserves on every frame: the bottom 30% of the client area, at least 240 px (start.ps1 never passes
#     --suite-reserve-bottom, so that default always holds). Owned = always just above the menu and hidden while the
#     menu is minimised. When the menu closes, an idle terminal closes with it; one that is running Claude Code gets
#     its border back and stays as a normal window, so the session is not lost (it closes when Claude Code ends).
#   - The Suite window is found by what start.ps1 already wrote: the process whose file is .suite\gates.json
#     paths.runtimeExe and whose window title is suite_menu.json "title". No window found within 60 s: an idle
#     terminal closes itself; one that already runs Claude Code is shown as a normal window.
#   - Requests reach it over a named pipe that only this Windows user can open (opensuite-dock-<hash of the folder>).
#     One line each: "run|<command>|<auto|on|off>". <command> must be empty or a shipped Suite command
#     (^[a-z0-9-]{1,40}$ AND .claude\skills\<command>\SKILL.md): anything else is refused and nothing is typed. No
#     other text can be sent through the pipe.
#       no Claude Code running here  -> tools\claude_launch.ps1 starts it in this console (reply "started")
#       Claude Code running here     -> "/<command>" + Enter is typed into the session (reply "typed"); an empty
#                                       command only brings the terminal forward (reply "focused")
#   - .suite\dock.json = {pid, started_utc, pipe, console_hwnd, claude_running}, written (tmp + rename) at start and
#     each time Claude Code starts or ends here, and removed at exit. A file left by a crash is harmless: it is trusted
#     only while <pid> is alive AND started at <started_utc>.
#   - Closing the Suite while Claude Code runs here: the Suite asks whether to close this terminal too (the session
#     ends) or keep it open as its own window (the default; it closes when Claude Code ends).
#
# MODES
#   (none)   client: with -Run, send the request to the live terminal, or start one that runs it at once; without
#            -Run, make sure a terminal is up (idle). Called in-process by open_claude_code.ps1.
#   -Shell   the terminal itself (runs inside the conhost window; not for people to start).
# OFF SWITCH: .suite\settings.json "docked_terminal": false = no docked terminal; the buttons open a window instead.
# EXIT (client): 0 delivered or started; 4 refused command name; 5 switched off; 6 could not dock (the caller then
#   opens a normal window).
param([switch]$Shell, [switch]$Run, [string]$Command = '',
      [ValidateSet('auto', 'on', 'off')][string]$RemoteControl = 'auto')
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
$state = Join-Path $root '.suite'
$dockFile = Join-Path $state 'dock.json'
$logPath = Join-Path $state 'suite_scripts.log'
$ps = Join-Path $env:SystemRoot 'System32\WindowsPowerShell\v1.0\powershell.exe'

function Write-SuiteLog([string]$m) {
  try { [IO.File]::AppendAllText($logPath, ((Get-Date).ToString('s') + ' [dock_terminal] ' + $m + "`r`n")) } catch { }
}
function Test-SuiteCommand([string]$c) {
  if (-not $c) { return $true }
  return (($c -cmatch '^[a-z0-9-]{1,40}$') -and
          (Test-Path -LiteralPath (Join-Path $root ('.claude\skills\' + $c + '\SKILL.md')) -PathType Leaf))
}
function Get-PipeName {
  $sha = [Security.Cryptography.SHA256]::Create()
  try { $h = $sha.ComputeHash([Text.Encoding]::UTF8.GetBytes($root.ToLowerInvariant())) } finally { $sha.Dispose() }
  return ('opensuite-dock-' + (-join ($h[0..7] | ForEach-Object { $_.ToString('x2') })))
}
function Get-StartUtc([int]$id) {
  try { return (Get-Process -Id $id -ErrorAction Stop).StartTime.ToUniversalTime().ToString('yyyy-MM-ddTHH:mm:ssZ') } catch { return '' }
}
# The live terminal's dock.json as an object, or $null.
function Get-LiveDock {
  try {
    $d = Get-Content -Raw -LiteralPath $dockFile -ErrorAction Stop | ConvertFrom-Json
    if ([int]$d.pid -gt 0 -and $d.started_utc -and (Get-StartUtc ([int]$d.pid)) -eq [string]$d.started_utc) { return $d }
  } catch { }
  return $null
}
function Send-Dock([string]$pipe, [string]$line) {
  $c = New-Object IO.Pipes.NamedPipeClientStream('.', $pipe, [IO.Pipes.PipeDirection]::InOut)
  try {
    $c.Connect(1500)
    $b = [Text.Encoding]::ASCII.GetBytes($line + "`n")
    $c.Write($b, 0, $b.Length); $c.Flush()
    $rd = New-Object IO.StreamReader($c, [Text.Encoding]::ASCII)
    $t = $rd.ReadLineAsync()
    if ($t.Wait(5000)) { return [string]$t.Result }
    return ''
  } catch { return '' } finally { $c.Dispose() }
}
function Add-DockNative {
  if ('OpenSuiteDock.Native' -as [type]) { return }
  Add-Type -Namespace OpenSuiteDock -Name Native -MemberDefinition @'
[StructLayout(LayoutKind.Sequential)] public struct RECT { public int L, T, R, B; }
[StructLayout(LayoutKind.Sequential)] public struct POINT { public int X, Y; }
[StructLayout(LayoutKind.Explicit, CharSet = CharSet.Unicode)] public struct INPUT_RECORD {
  [FieldOffset(0)] public ushort EventType; [FieldOffset(4)] public int bKeyDown; [FieldOffset(8)] public ushort wRepeatCount;
  [FieldOffset(10)] public ushort wVirtualKeyCode; [FieldOffset(12)] public ushort wVirtualScanCode;
  [FieldOffset(14)] public char UnicodeChar; [FieldOffset(16)] public uint dwControlKeyState; }
[DllImport("kernel32.dll")] public static extern IntPtr GetConsoleWindow();
[DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)] static extern IntPtr CreateFileW(string n, uint access, uint share, IntPtr sa, uint disp, uint flags, IntPtr tmpl);
[DllImport("kernel32.dll", SetLastError = true)] static extern bool WriteConsoleInputW(IntPtr h, INPUT_RECORD[] r, uint n, out uint written);
[DllImport("kernel32.dll")] static extern bool CloseHandle(IntPtr h);
[DllImport("user32.dll")] public static extern bool IsWindow(IntPtr h);
[DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
[DllImport("user32.dll")] public static extern bool IsIconic(IntPtr h);
[DllImport("user32.dll")] public static extern bool ShowWindow(IntPtr h, int cmd);
[DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr h);
[DllImport("user32.dll")] static extern bool GetClientRect(IntPtr h, out RECT r);
[DllImport("user32.dll")] static extern bool GetWindowRect(IntPtr h, out RECT r);
[DllImport("user32.dll")] static extern bool ClientToScreen(IntPtr h, ref POINT p);
[DllImport("user32.dll")] static extern bool SetWindowPos(IntPtr h, IntPtr after, int x, int y, int w, int hh, uint flags);
[DllImport("user32.dll", EntryPoint = "GetWindowLongPtrW")] static extern IntPtr GetWindowLongPtr(IntPtr h, int i);
[DllImport("user32.dll", EntryPoint = "SetWindowLongPtrW")] static extern IntPtr SetWindowLongPtr(IntPtr h, int i, IntPtr v);
[DllImport("user32.dll", CharSet = CharSet.Unicode)] static extern int GetClassNameW(IntPtr h, System.Text.StringBuilder s, int n);
[DllImport("user32.dll")] static extern short VkKeyScanW(char c);
[DllImport("user32.dll")] static extern uint MapVirtualKeyW(uint code, uint type);
[DllImport("user32.dll")] static extern bool SetProcessDPIAware();
[DllImport("user32.dll")] static extern bool SetProcessDpiAwarenessContext(IntPtr v);
const long WS_POPUP = 0x80000000L, WS_FRAME = 0x00CF0000L, WS_EX_EDGES = 0x00040300L;
// Pixels must mean the same here as in the menu's own process (it is DPI aware).
public static void DpiAware() { try { if (SetProcessDpiAwarenessContext(new IntPtr(-4))) return; } catch { } try { SetProcessDPIAware(); } catch { } }
public static string ClassName(IntPtr h) { var s = new System.Text.StringBuilder(64); GetClassNameW(h, s, 64); return s.ToString(); }
public static IntPtr Owner(IntPtr h) { return GetWindowLongPtr(h, -8); }
public static long Style(IntPtr h) { return GetWindowLongPtr(h, -16).ToInt64(); }
// The menu's strip in screen pixels {x, y, w, h}: the bottom 30% of the client area, at least 240 px (never more than
// the client). null = no client area now (minimised).
public static int[] Strip(IntPtr suite) {
  RECT r; if (!GetClientRect(suite, out r)) return null;
  int cw = r.R - r.L, ch = r.B - r.T; if (cw <= 0 || ch <= 0) return null;
  POINT p = new POINT(); if (!ClientToScreen(suite, ref p)) return null;
  int res = Math.Min(ch, Math.Max(240, (ch * 3) / 10));
  return new int[] { p.X, p.Y + ch - res, cw, res };
}
public static int[] WinRect(IntPtr h) { RECT r; if (!GetWindowRect(h, out r)) return null; return new int[] { r.L, r.T, r.R - r.L, r.B - r.T }; }
public static void Dock(IntPtr con, IntPtr suite) {
  long st = (GetWindowLongPtr(con, -16).ToInt64() & ~WS_FRAME) | WS_POPUP;
  SetWindowLongPtr(con, -16, new IntPtr(st));
  SetWindowLongPtr(con, -20, new IntPtr(GetWindowLongPtr(con, -20).ToInt64() & ~WS_EX_EDGES));
  SetWindowLongPtr(con, -8, suite);
  SetWindowPos(con, IntPtr.Zero, 0, 0, 0, 0, 0x0037);   // NOSIZE NOMOVE NOZORDER NOACTIVATE FRAMECHANGED
}
public static void Undock(IntPtr con) {
  SetWindowLongPtr(con, -8, IntPtr.Zero);
  long st = (GetWindowLongPtr(con, -16).ToInt64() & ~WS_POPUP) | WS_FRAME;
  SetWindowLongPtr(con, -16, new IntPtr(st));
  SetWindowPos(con, IntPtr.Zero, 0, 0, 0, 0, 0x0037);
}
public static void Place(IntPtr con, int x, int y, int w, int h) { SetWindowPos(con, IntPtr.Zero, x, y, w, h, 0x0014); }   // NOZORDER NOACTIVATE
// Key presses into THIS console's input, as if typed. Returns how many records the console took.
public static int TypeText(string s) {
  IntPtr h = CreateFileW("CONIN$", 0xC0000000, 3, IntPtr.Zero, 3, 0, IntPtr.Zero);
  if (h == new IntPtr(-1)) return -1;
  try {
    var recs = new INPUT_RECORD[s.Length * 2];
    for (int i = 0; i < s.Length; i++) {
      char c = s[i]; short vk = (c == '\r') ? (short)0x0D : VkKeyScanW(c);
      ushort code = (ushort)(vk == -1 ? 0 : (vk & 0xFF));
      uint ctl = (vk != -1 && (vk & 0x100) != 0) ? 0x10u : 0u;   // SHIFT_PRESSED
      for (int d = 0; d < 2; d++) {
        var r = new INPUT_RECORD(); r.EventType = 1; r.bKeyDown = (d == 0) ? 1 : 0; r.wRepeatCount = 1;
        r.wVirtualKeyCode = code; r.wVirtualScanCode = (ushort)MapVirtualKeyW(code, 0); r.UnicodeChar = c; r.dwControlKeyState = ctl;
        recs[i * 2 + d] = r;
      }
    }
    uint n; if (!WriteConsoleInputW(h, recs, (uint)recs.Length, out n)) return -1;
    return (int)n;
  } finally { CloseHandle(h); }
}
'@
}

# ---------------------------------------------------------------------------------------------------------------
# Client
if (-not $Shell) {
  if (-not (Test-SuiteCommand $Command)) { Write-Output ('REFUSED: "' + $Command + '" is not a Suite command (see AGENTS.md).'); exit 4 }
  try {
    $set = Get-Content -Raw -LiteralPath (Join-Path $state 'settings.json') -ErrorAction Stop | ConvertFrom-Json
    if ($set.docked_terminal -eq $false) { Write-SuiteLog 'client: docked_terminal is off in settings.json'; exit 5 }
  } catch { }
  $live = Get-LiveDock
  if ($live -and -not $Run) { exit 0 }
  if ($live) {
    $reply = Send-Dock ([string]$live.pipe) ('run|' + $Command + '|' + $RemoteControl)
    Write-SuiteLog ('client: run command="' + $Command + '" rc=' + $RemoteControl + ' -> live terminal pid ' + $live.pid + ' replied "' + $reply + '"')
    if ($reply -notmatch '^(started|typed|focused)$') { exit 6 }
  } else {
    $conhost = Join-Path $env:SystemRoot 'System32\conhost.exe'
    if (-not (Test-Path -LiteralPath $conhost -PathType Leaf)) { Write-SuiteLog 'client: no conhost.exe on this system'; exit 6 }
    New-Item -ItemType Directory -Force -Path $state | Out-Null
    $a = '"' + $ps + '" -NoProfile -ExecutionPolicy Bypass -File "' + $PSCommandPath + '" -Shell -RemoteControl ' + $RemoteControl
    if ($Run) { $a += ' -Run' }
    if ($Command) { $a += ' -Command ' + $Command }
    try { Start-Process -FilePath $conhost -ArgumentList $a -WorkingDirectory $root -WindowStyle Hidden }
    catch { Write-SuiteLog ('client: conhost did not start: ' + $_.Exception.Message); exit 6 }
    for ($i = 0; $i -lt 100 -and -not $live; $i++) { Start-Sleep -Milliseconds 150; $live = Get-LiveDock }
    Write-SuiteLog ('client: started a terminal (run=' + [bool]$Run + ' command="' + $Command + '") -> ' + $(if ($live) { 'pid ' + $live.pid } else { 'NOT up after 15 s' }))
    if (-not $live) { exit 6 }
  }
  if ($Run) {
    # This process was started by the menu the person just clicked, so it may hand the keyboard to the terminal.
    try { Add-DockNative; [void][OpenSuiteDock.Native]::SetForegroundWindow([IntPtr][long]$live.console_hwnd) } catch { }
  }
  exit 0
}

# ---------------------------------------------------------------------------------------------------------------
# The terminal (inside the conhost window)
New-Item -ItemType Directory -Force -Path $state | Out-Null
$Host.UI.RawUI.WindowTitle = 'OpenSuite terminal'
if (-not (Test-SuiteCommand $Command)) { $Command = '' }
Add-DockNative
[OpenSuiteDock.Native]::DpiAware()
$con = [OpenSuiteDock.Native]::GetConsoleWindow()
# Only a real console window can be docked (inside Windows Terminal the console window is a hidden stand-in).
$dockable = ($con -ne [IntPtr]::Zero) -and ([OpenSuiteDock.Native]::ClassName($con) -eq 'ConsoleWindowClass')
$title = 'OpenSuite'
try { $title = [string](Get-Content -Raw -LiteralPath (Join-Path $root 'suite_menu.json') | ConvertFrom-Json).title } catch { }
$pipe = Get-PipeName
$shared = [hashtable]::Synchronized(@{ exit = $false; running = $false; docked = $false; noSuite = (-not $dockable)
                                        queue = [Collections.Queue]::Synchronized((New-Object Collections.Queue)) })
if ($Run) { $shared.running = $true; $shared.queue.Enqueue(@{ command = $Command; rc = $RemoteControl }) }

$myStart = Get-StartUtc $PID
# claude_running: true while Claude Code runs here. The Suite reads it when it closes: an idle terminal closes by
# itself, a busy one would stay, so the Suite asks the person whether to close it.
function Write-DockFile([bool]$claudeRunning) {
  try {
    $j = [ordered]@{ pid = $PID; started_utc = $myStart; pipe = $pipe; console_hwnd = $con.ToInt64(); claude_running = $claudeRunning }
    [IO.File]::WriteAllText($dockFile + '.tmp', ($j | ConvertTo-Json -Compress), (New-Object Text.UTF8Encoding($false)))
    Move-Item -Force -LiteralPath ($dockFile + '.tmp') -Destination $dockFile
  } catch { Write-SuiteLog ('terminal: dock.json not written: ' + $_.Exception.Message) }
}
Write-DockFile $false
Write-SuiteLog ('terminal: up, pid ' + $PID + ', pipe ' + $pipe + ', dockable=' + $dockable)

# Keeps the console over the menu's strip. Its own thread: the main one is busy while Claude Code runs.
$follower = {
  function L([string]$m) { try { [IO.File]::AppendAllText($logPath, ((Get-Date).ToString('s') + ' [dock_terminal] follow: ' + $m + "`r`n")) } catch { } }
  function Find-Suite {
    try {
      $exe = [string](Get-Content -Raw -LiteralPath (Join-Path $root '.suite\gates.json') -ErrorAction Stop | ConvertFrom-Json).paths.runtimeExe
      if (-not $exe) { return [IntPtr]::Zero }
      foreach ($p in @(Get-Process -Name ([IO.Path]::GetFileNameWithoutExtension($exe)) -ErrorAction SilentlyContinue)) {
        try { if ($p.MainWindowHandle -ne [IntPtr]::Zero -and $p.MainWindowTitle -eq $title -and $p.Path -eq $exe) { return $p.MainWindowHandle } } catch { }
      }
    } catch { }
    return [IntPtr]::Zero
  }
  $N = [OpenSuiteDock.Native]
  $suite = [IntPtr]::Zero; $gone = $false; $last = ''; $t0 = [DateTime]::UtcNow; $nextFind = $t0
  while (-not $shared.exit) {
    try {
      if ($suite -ne [IntPtr]::Zero -and -not $N::IsWindow($suite)) {
        # The menu went away without taking this window along: stand alone while Claude Code runs, else close.
        $suite = [IntPtr]::Zero; $gone = $true; $shared.docked = $false
        if ($N::IsWindow($con)) { $N::Undock($con) }
        L 'the Suite window is gone'
      }
      if ($gone) { if (-not $shared.running) { $shared.exit = $true }; Start-Sleep -Milliseconds 300; continue }
      if ($suite -eq [IntPtr]::Zero) {
        if ([DateTime]::UtcNow -ge $nextFind) {
          $nextFind = [DateTime]::UtcNow.AddMilliseconds(500)
          $suite = Find-Suite
          if ($suite -ne [IntPtr]::Zero) { $N::Dock($con, $suite); $last = ''; L ('docked to window ' + $suite.ToInt64()) }
          elseif (-not $shared.noSuite -and ([DateTime]::UtcNow - $t0).TotalSeconds -gt 60) { $shared.noSuite = $true; L 'no Suite window after 60 s' }
        }
        if ($suite -eq [IntPtr]::Zero) { Start-Sleep -Milliseconds 100; continue }
      }
      if (-not $N::IsIconic($suite)) {
        $want = $N::Strip($suite)
        if ($want) {
          $k = $want -join ','
          $have = $N::WinRect($con)
          if ($k -ne $last -or -not $have -or $have[0] -ne $want[0] -or $have[1] -ne $want[1]) {
            $N::Place($con, $want[0], $want[1], $want[2], $want[3]); $last = $k
          }
          if (-not $shared.docked) { [void]$N::ShowWindow($con, 8); $shared.docked = $true; $shared.noSuite = $false }   # SW_SHOWNA
        }
      }
    } catch { L ('error: ' + $_.Exception.Message) }
    Start-Sleep -Milliseconds 60
  }
}

# Takes the buttons' requests. Its own thread, for the same reason.
$server = {
  function L([string]$m) { try { [IO.File]::AppendAllText($logPath, ((Get-Date).ToString('s') + ' [dock_terminal] pipe: ' + $m + "`r`n")) } catch { } }
  function Answer([string]$line) {
    if ($line.Length -gt 100) { return 'refused: bad request' }
    $p = $line.Split('|')
    if ($p.Count -ne 3 -or $p[0] -cne 'run' -or @('auto', 'on', 'off') -cnotcontains $p[2]) { return 'refused: bad request' }
    $c = $p[1]
    if ($c -and -not (($c -cmatch '^[a-z0-9-]{1,40}$') -and
        (Test-Path -LiteralPath (Join-Path $root ('.claude\skills\' + $c + '\SKILL.md')) -PathType Leaf))) { return 'refused: not a Suite command' }
    if ($shared.running) {
      if (-not $c) { return 'focused' }
      # The text first, Enter a moment later: a program that reads a burst of keys as a paste would keep the Enter as
      # a line break instead of sending the command.
      if ([OpenSuiteDock.Native]::TypeText('/' + $c) -lt 0) { return 'refused: the console did not take the keys' }
      Start-Sleep -Milliseconds 400
      [void][OpenSuiteDock.Native]::TypeText("`r")
      return 'typed'
    }
    $shared.running = $true
    $shared.queue.Enqueue(@{ command = $c; rc = $p[2] })
    return 'started'
  }
  $sec = New-Object IO.Pipes.PipeSecurity
  $sec.AddAccessRule((New-Object IO.Pipes.PipeAccessRule([Security.Principal.WindowsIdentity]::GetCurrent().User, 'FullControl', 'Allow')))
  while (-not $shared.exit) {
    $srv = $null
    try {
      $srv = New-Object IO.Pipes.NamedPipeServerStream($pipe, [IO.Pipes.PipeDirection]::InOut, 1,
               [IO.Pipes.PipeTransmissionMode]::Byte, [IO.Pipes.PipeOptions]::Asynchronous, 1024, 1024, $sec)
      $srv.WaitForConnection()
      $rd = New-Object IO.StreamReader($srv, [Text.Encoding]::ASCII, $false, 256, $true)
      $t = $rd.ReadLineAsync()
      $line = ''
      if ($t.Wait(2000)) { $line = [string]$t.Result }
      $reply = Answer $line
      L ('"' + $line.Substring(0, [Math]::Min(100, $line.Length)) + '" -> ' + $reply)
      $b = [Text.Encoding]::ASCII.GetBytes($reply + "`n")
      $srv.Write($b, 0, $b.Length); $srv.Flush(); $srv.WaitForPipeDrain()
    } catch { L ('error: ' + $_.Exception.Message); Start-Sleep -Milliseconds 200 }
    finally { if ($srv) { $srv.Dispose() } }
  }
}

function Start-Background([scriptblock]$code) {
  $rs = [runspacefactory]::CreateRunspace(); $rs.Open()
  foreach ($v in 'shared', 'con', 'root', 'logPath', 'title', 'pipe') { $rs.SessionStateProxy.SetVariable($v, (Get-Variable -Name $v -ValueOnly)) }
  $p = [powershell]::Create(); $p.Runspace = $rs
  [void]$p.AddScript($code.ToString()); [void]$p.BeginInvoke()
}
if ($dockable) { Start-Background $follower }
Start-Background $server

$idleLine = 'Press a button in the menu above, or press Enter here, to start Claude Code.'
Write-Host 'OpenSuite terminal: Claude Code runs here.'
if (-not $Run) { Write-Host $idleLine }
$shown = $false
try {
  while (-not $shared.exit) {
    # Never docked (no Suite window, or not a dockable console): an idle terminal has no reason to stay; a busy one
    # is shown as a normal window. A terminal that was started hidden must never stay hidden with work in it.
    if ($shared.noSuite -and -not $shared.docked -and -not $shown) {
      if (-not $shared.running -and $dockable) { break }
      if ($con -ne [IntPtr]::Zero) { [void][OpenSuiteDock.Native]::ShowWindow($con, 5) }
      $shown = $true
    }
    $req = $null
    if ($shared.queue.Count) { $req = $shared.queue.Dequeue() }
    else {
      [Console]::TreatControlCAsInput = $true     # Ctrl+C at the idle line must not close the terminal
      while ([Console]::KeyAvailable) {
        if ([Console]::ReadKey($true).Key -eq 'Enter' -and -not $shared.running) { $shared.running = $true; $req = @{ command = ''; rc = 'auto' }; break }
      }
    }
    if (-not $req) { Start-Sleep -Milliseconds 100; continue }
    [Console]::TreatControlCAsInput = $false
    $argv = @('-NoProfile', '-ExecutionPolicy', 'Bypass', '-File', (Join-Path $PSScriptRoot 'claude_launch.ps1'),
              '-RemoteControl', [string]$req.rc, '-Docked')
    if ($req.command) { $argv += @('-Command', [string]$req.command) }
    $rc = -1
    Write-DockFile $true
    try { & $ps @argv; $rc = $LASTEXITCODE } catch { Write-Host ('Not started: ' + $_.Exception.Message) }
    $shared.running = $false
    Write-DockFile $false
    Write-SuiteLog ('terminal: claude_launch command="' + $req.command + '" exit=' + $rc)
    Write-Host ''
    Write-Host ('Claude Code ended (exit ' + $rc + ').')
    Write-Host $idleLine
  }
} finally {
  $shared.exit = $true
  try { if ((Get-Content -Raw -LiteralPath $dockFile -ErrorAction Stop | ConvertFrom-Json).pid -eq $PID) { Remove-Item -Force -LiteralPath $dockFile } } catch { }
  Write-SuiteLog 'terminal: closed'
}
# Not a plain "exit": the pipe thread sits in a blocking wait, and PowerShell's own shutdown can wait on it for good
# (seen: the process stayed after "closed" and kept the pipe name busy). This ends the process, threads and all.
[Environment]::Exit(0)
