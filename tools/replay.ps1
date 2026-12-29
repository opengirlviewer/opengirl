# tools/replay.ps1 - play one .nrpcap capture in OpenGirl, offline, and keep the logs (2026-12-13).
# PURE ASCII.
#
# The viewer replays with --replay-mode: no login, and every non-loopback network attempt is refused IN THE VIEWER and
# reported as [REPLAY-EGRESS-VIOLATION]. This script launches it through tools\u10_replay_job_launcher.ps1, which refuses
# any argv without replay mode and runs the viewer in a Job object (kill-on-close; the whole tree dies at -TimeoutSec).
#
# ASSETS: a replay is hermetic only with the capture's asset bundle, <capture>.assets\ (textures/meshes the session did
# not fetch over HTTP: disk-cache hits, the mesh worker). A recording writes that bundle itself when the
# recording ends. Without it the script refuses; -AllowNoAssets runs anyway (misses are logged as [REPLAY-MISS]).
# Another bundle dir: -AssetDir (sets OPENGIRL_VACUUM_DIR).
#
# USAGE: powershell -NoProfile -ExecutionPolicy Bypass -File tools\replay.ps1 -Capture <file.nrpcap>
#          [-Exe <opengirl.exe>] [-FrameTarget N] [-PauseAtEof] [-TimeoutSec 1800] [-OutDir <dir>]
#          [-AssetDir <dir>] [-AllowNoAssets] [-Hold]
#   -Exe          default: the exe of this clone's last 'cabal build exe:opengirl' (run run.bat once: it stages the DLLs
#                 and shaders beside the exe)
#   -FrameTarget  >0: deterministic time (--replay-deterministic-time --replay-frame-target N): plays the recording
#                 frame by frame instead of by the clock and stops at frame N, so runs are comparable. Byte-identical
#                 frames between two runs are not proven: two runs of the same build can differ in pixels, so compare
#                 against an A/A floor (run the same build twice) and count only a difference larger than that
#   Without -FrameTarget, on a slow GPU a replay can take much longer than the recording; it ends when the viewer has
#   drawn as many frames as were recorded.
#   -Hold         wait for Enter before any exit but 0 (the Suite menu passes it: its console closes with the script)
#   -PauseAtEof   hold the last frame (OPENGIRL_REPLAY_PAUSE_AT_EOF=1); the run then ends when you close the viewer
#                 window, or at -TimeoutSec (exit 124 from the launcher); either counts as a pass when EOF was reached
# Child env defaults (only when the caller has not set them): OPENGIRL_CRASH_CONSENT=declined,
# OPENGIRL_FIRSTRUN_CONSENT=allowed, OPENGIRL_AUTOUPDATE=0, OPENGIRL_PERF_LOG=1 + OPENGIRL_PERF_LOG_PATH=<OutDir>\replay.perf.csv
# + OPENGIRL_PERF_LOG_GATE=1 (the CSV starts at frame 1, as in replay_bench.ps1).
# OUT: <OutDir>\viewer.out.txt / viewer.err.txt / launch.txt / replay_summary.txt
#      (default OutDir: <repo>\dist-newstyle\replay-local\<capture>-<yyyyMMdd-HHmmss> in an OpenGirl checkout,
#       <suiteRoot>\runs\replay\<capture>-<yyyyMMdd-HHmmss> in OpenSuite)
# EXIT: 0 EOF reached, no egress violation; 1 no EOF (died, timed out, or stopped by rule B below); 2 VOID (egress
#       violation); 3 refused.
#
# WATCHED STOPS (2026-12-14). The viewer's log is read while it runs; two targeted stops, never a bare timer:
#   A  EXIT HANG: the viewer printed "[SHUTDOWN] complete" (its perf CSV closes right after the end line, at
#      "[SHUTDOWN] step=perf-csv-close", and its log writers are sealed before "complete") but the process is still
#      alive 10 s later -> this script closes the launcher, whose Job (kill-on-close) ends the viewer and its helpers.
#      A "Done" line with no "[SHUTDOWN] complete" within 60 s gets the same close; the summary says so. With
#      -PauseAtEof the held frame is never cut: rule A waits for the window to be closed.
#   B  NO EVENT-QUEUE GRANT: "[EQG] EventQueueGet capability not available" (and no "EventQueueGet loop forked" after
#      it) while the replay has handed the viewer event-queue messages ([TRAJECTORY] "eqgCum" > 0): nothing can drain
#      them, so the replay can never end. No end line 30 s after both -> stop, exit 1, a plain line saying what to do.
#      A capture without event-queue messages (eqgCum stays 0) is never stopped by B, however long it runs.
param(
  [Parameter(Mandatory = $true)][string]$Capture,
  [string]$Exe = '',
  [int]$FrameTarget = 0,
  [switch]$PauseAtEof,
  [ValidateRange(30, 86400)][int]$TimeoutSec = 1800,
  [string]$OutDir = '',
  [string]$AssetDir = '',
  [switch]$AllowNoAssets,
  [switch]$Hold
)
# Stop-Here: the menu runs this script in a console window of its own, which closes the moment the script ends, so a
# message on the way out could not be read. The menu passes -Hold: then a stop that is not a success waits for Enter.
function Stop-Here([int]$code) {
  if ($Hold -and $code -ne 0) { try { [void](Read-Host 'Press Enter to close this window') } catch { } }
  exit $code
}
. (Join-Path $PSScriptRoot 'opengirl_env.ps1')   # [NAME-SCRUB] pre-rename setting names still read
$ErrorActionPreference = 'Stop'
function Say([string]$m) { Write-Output ('[replay] ' + $m) }
$repo = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).Path.TrimEnd('\')

if ($env:OPENGIRL_NETCAPTURE_PATH) { Say 'REFUSED: OPENGIRL_NETCAPTURE_PATH is set (that records a session; unset it to replay)'; Stop-Here 3 }
if (-not (Test-Path -LiteralPath $Capture -PathType Leaf)) { Say ('REFUSED: no capture file ' + $Capture); Stop-Here 3 }
$cap = (Resolve-Path -LiteralPath $Capture).Path
$capName = [IO.Path]::GetFileNameWithoutExtension($cap)

# Asset bundle.
$bundle = if ($AssetDir) { $AssetDir } else { $cap + '.assets' }
$haveBundle = Test-Path -LiteralPath $bundle -PathType Container
if (-not $haveBundle -and -not $AllowNoAssets) {
  Say ('REFUSED: no asset bundle ' + $bundle + ' - the replay would not be hermetic.')
  Say 'OpenGirl writes <capture>.assets when a recording ends normally: a capture you copied needs that folder beside it.'
  Say 'From a command line, -AssetDir names another bundle and -AllowNoAssets plays it without (textures and meshes missing).'
  Stop-Here 3
}

# Viewer exe + runtime beside it.
if (-not $Exe) {
  $cabal = Get-Command cabal -ErrorAction SilentlyContinue
  if ($cabal) {
    try { $ea = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
          Push-Location -LiteralPath $repo
          $Exe = [string](@(& $cabal.Source list-bin exe:opengirl 2>$null) | Select-Object -Last 1) }
    catch { } finally { Pop-Location; $ErrorActionPreference = $ea }
    $Exe = $Exe.Trim()
  }
}
if (-not $Exe -or -not (Test-Path -LiteralPath $Exe -PathType Leaf)) { Say 'REFUSED: no viewer exe (build it: run.bat, or pass -Exe)'; Stop-Here 3 }
$exeDir = Split-Path -Parent (Resolve-Path -LiteralPath $Exe).Path
$missing = @()
if (-not (Test-Path -LiteralPath (Join-Path $exeDir 'sl-engine-dll.dll'))) { $missing += 'sl-engine-dll.dll' }
if (-not @(Get-ChildItem -LiteralPath (Join-Path $exeDir 'shaders') -Filter '*.spv' -File -ErrorAction SilentlyContinue).Count) { $missing += 'shaders\*.spv' }
if ($missing.Count) { Say ('REFUSED: ' + $exeDir + ' lacks ' + ($missing -join ', ') + ' (in a source clone run tools\stage_runtime.ps1, or run.bat: they put these beside the exe)'); Stop-Here 3 }

$launcher = Join-Path $PSScriptRoot 'u10_replay_job_launcher.ps1'
if (-not (Test-Path -LiteralPath $launcher)) { Say ('REFUSED: missing ' + $launcher); Stop-Here 3 }

if (-not $OutDir) {
  # In an OpenGirl checkout: <repo>\dist-newstyle\replay-local\...; in OpenSuite (no opengirlH.cabal at the root):
  # <suiteRoot>\runs\replay\..., which is where the Suite menu looks.
  $base = if (Test-Path -LiteralPath (Join-Path $repo 'opengirlH.cabal')) { 'dist-newstyle\replay-local' } else { 'runs\replay' }
  $OutDir = Join-Path $repo ($base + '\' + $capName + '-' + (Get-Date -Format 'yyyyMMdd-HHmmss'))
}
New-Item -ItemType Directory -Force -Path $OutDir | Out-Null
$OutDir = (Resolve-Path -LiteralPath $OutDir).Path

# Viewer argv -> the launcher's base64 JSON envelope.
$argv = @('--replay-mode', '--replay-capture', $cap)
if ($FrameTarget -gt 0) { $argv += @('--replay-deterministic-time', '--replay-frame-target', [string]$FrameTarget) }
$b64 = [Convert]::ToBase64String([Text.Encoding]::UTF8.GetBytes((ConvertTo-Json -InputObject ([string[]]$argv) -Compress)))

# Child env: defaults only where the caller has not chosen; restored afterwards.
$envSet = [ordered]@{
  OPENGIRL_CRASH_CONSENT = 'declined'; OPENGIRL_FIRSTRUN_CONSENT = 'allowed'; OPENGIRL_AUTOUPDATE = '0'
  OPENGIRL_PERF_LOG = '1'; OPENGIRL_PERF_LOG_PATH = (Join-Path $OutDir 'replay.perf.csv')
  # From frame 1, as replay_bench.ps1 pins it: the viewer's own default (900) wrote no CSV at all for a short replay.
  OPENGIRL_PERF_LOG_GATE = '1'
}
if ($PauseAtEof) { $envSet['OPENGIRL_REPLAY_PAUSE_AT_EOF'] = '1' }
if ($AssetDir) { $envSet['OPENGIRL_VACUUM_DIR'] = (Resolve-Path -LiteralPath $AssetDir).Path }
$saved = @{}
foreach ($k in @($envSet.Keys)) {
  $cur = [Environment]::GetEnvironmentVariable($k, 'Process')
  $saved[$k] = $cur
  $force = ($k -eq 'OPENGIRL_REPLAY_PAUSE_AT_EOF' -or $k -eq 'OPENGIRL_VACUUM_DIR')
  if ($force -or $null -eq $cur) { [Environment]::SetEnvironmentVariable($k, [string]$envSet[$k], 'Process') }
}
$perfPath = [string]$env:OPENGIRL_PERF_LOG_PATH

$vo = Join-Path $OutDir 'viewer.out.txt'; $ve = Join-Path $OutDir 'viewer.err.txt'; $lo = Join-Path $OutDir 'launch.txt'
Say ('capture=' + $cap + ' bundle=' + $(if ($haveBundle) { $bundle } else { 'NONE (-AllowNoAssets)' }) + ' exe=' + $Exe)
Say ('frameTarget=' + $FrameTarget + ' pauseAtEof=' + [bool]$PauseAtEof + ' timeoutSec=' + $TimeoutSec + ' out=' + $OutDir)
# Watched-stop timings (see WATCHED STOPS above).
$HangGraceSec = 10; $DoneNoShutdownSec = 60; $NoGrantSec = 30; $PollMs = 500
# Tail of one viewer log: only the bytes added since the last read, decoded with a persistent UTF-8 decoder (a character
# split across two reads stays whole); returns the new COMPLETE lines as one string, the partial last line is carried.
function New-Tail([string]$path) { @{ path = $path; pos = [long]0; carry = ''; dec = [Text.Encoding]::UTF8.GetDecoder() } }
function Read-Tail($t) {
  $fs = $null
  try {
    if (-not (Test-Path -LiteralPath $t.path)) { return '' }
    $fs = [IO.File]::Open($t.path, [IO.FileMode]::Open, [IO.FileAccess]::Read, [IO.FileShare]'ReadWrite,Delete')
    $len = $fs.Length
    if ($len -le $t.pos) { return '' }
    $null = $fs.Seek($t.pos, [IO.SeekOrigin]::Begin)
    $buf = New-Object byte[] ([int][Math]::Min([long]16MB, $len - $t.pos))
    $n = $fs.Read($buf, 0, $buf.Length)
    $t.pos += $n
    $chars = New-Object char[] ($t.dec.GetCharCount($buf, 0, $n))
    $null = $t.dec.GetChars($buf, 0, $n, $chars, 0)
    $text = $t.carry + (New-Object string (, $chars))
    $cut = $text.LastIndexOf([char]10)
    if ($cut -lt 0) { $t.carry = $text; return '' }
    $t.carry = $text.Substring($cut + 1)
    return $text.Substring(0, $cut + 1)
  } catch { return '' } finally { if ($fs) { $fs.Dispose() } }
}
$reEnd = New-Object Text.RegularExpressions.Regex '\[Replay\] (EOF|Done) at frame[^\r\n]*'
$reShut = New-Object Text.RegularExpressions.Regex '(?m)^\[SHUTDOWN\] complete'
$reEqgHeld = New-Object Text.RegularExpressions.Regex '\[TRAJECTORY\] [^\r\n]*"eqgCum":[1-9]'
$noCapText = '[EQG] EventQueueGet capability not available'
$forkText = 'EventQueueGet loop forked'

$t0 = Get-Date
$stop = ''; $endKind = ''; $endLine = ''; $tEnd = $null; $tShut = $null; $tNoCap = $null; $tEqgHeld = $null
$csvClosed = $false; $stopNote = ''; $leftAlive = @()
try {
  $lp = Start-Process -FilePath 'powershell.exe' -PassThru -NoNewWindow -RedirectStandardOutput $lo -RedirectStandardError (Join-Path $OutDir 'launch.err.txt') -ArgumentList @(
    '-NoProfile', '-ExecutionPolicy', 'Bypass', '-File', ('"' + $launcher + '"'),
    '-Executable', ('"' + $Exe + '"'), '-ArgumentJsonBase64', $b64, '-WorkingDirectory', ('"' + $exeDir + '"'),
    '-TimeoutSec', [string]$TimeoutSec, '-ChildStdoutPath', ('"' + $vo + '"'), '-ChildStderrPath', ('"' + $ve + '"'))
  $null = $lp.Handle   # keeps ExitCode readable once the launcher has exited
  $tails = @((New-Tail $vo), (New-Tail $ve))
  while (-not $lp.WaitForExit($PollMs)) {
    $now = Get-Date
    foreach ($t in $tails) {
      $text = Read-Tail $t
      if (-not $text) { continue }
      if (-not $tEnd) { $m = $reEnd.Match($text); if ($m.Success) { $tEnd = $now; $endKind = $m.Groups[1].Value; $endLine = $m.Value.Trim() } }
      if (-not $tShut -and $reShut.IsMatch($text)) { $tShut = $now }
      if (-not $csvClosed -and $text.Contains('[SHUTDOWN] step=perf-csv-close ok')) { $csvClosed = $true }
      if (-not $tEqgHeld -and $reEqgHeld.IsMatch($text)) { $tEqgHeld = $now }
      $iNo = $text.LastIndexOf($noCapText); $iFork = $text.LastIndexOf($forkText)
      if ($iNo -ge 0 -and $iNo -gt $iFork) { if (-not $tNoCap) { $tNoCap = $now } }
      elseif ($iFork -ge 0) { $tNoCap = $null }
    }
    $frameTxt = if ($endLine -match 'at frame (\d+)') { ' at frame ' + $Matches[1] } else { '' }
    if ($tShut -and ($now - $tShut).TotalSeconds -ge $HangGraceSec) {
      $stop = 'exit-hang'
      if ($tEnd) { Say ('Replay finished' + $frameTxt + '. The viewer saved its logs and closed down, but its process did not exit; closing it now (a known viewer exit hang).') }
      else { Say 'The viewer closed down without reaching the end of the recording, but its process did not exit; closing it now.' }
    } elseif ($tEnd -and $endKind -eq 'Done' -and -not $tShut -and ($now - $tEnd).TotalSeconds -ge $DoneNoShutdownSec) {
      $stop = 'shutdown-stuck'
      Say ('Replay finished' + $frameTxt + ', but the viewer has not finished closing down ' + $DoneNoShutdownSec + ' s later; closing it now. Its logs up to here are kept (the summary says whether the frame timings were saved).')
    } elseif (-not $tEnd -and $tNoCap -and $tEqgHeld) {
      $since = if ($tNoCap -gt $tEqgHeld) { $tNoCap } else { $tEqgHeld }
      if (($now - $since).TotalSeconds -ge $NoGrantSec) {
        $stop = 'no-grant'
        Say "This recording can't finish replaying (it has no event-queue grant), so it was stopped."
        Say "To replay it to a fixed frame, use 'Stop at a fixed frame' (-FrameTarget N); to replay it to the end, record it again."
      }
    }
    if ($stop) {
      # Closing the launcher closes its Job handle; kill-on-close ends the viewer and every helper it started.
      $kids = @()
      try { $kids = @(Get-CimInstance Win32_Process -Filter ('ParentProcessId=' + $lp.Id) -ErrorAction Stop | ForEach-Object { [int]$_.ProcessId }) } catch { }
      try { Stop-Process -Id $lp.Id -Force -ErrorAction Stop } catch { }
      $null = $lp.WaitForExit(10000)
      $deadline = (Get-Date).AddSeconds(10)
      do {
        $leftAlive = @($kids | Where-Object { Get-Process -Id $_ -ErrorAction SilentlyContinue })
        if (-not $leftAlive.Count) { break }
        Start-Sleep -Milliseconds 200
      } while ((Get-Date) -lt $deadline)
      foreach ($k in $leftAlive) { try { Stop-Process -Id $k -Force -ErrorAction Stop } catch { } }
      break
    }
  }
  $lrc = if ($stop) { 'stopped' } else { $lp.ExitCode }
} finally {
  foreach ($k in @($saved.Keys)) { [Environment]::SetEnvironmentVariable($k, $saved[$k], 'Process') }
}
$sec = [int]((Get-Date) - $t0).TotalSeconds

# Read the run (shared read: a viewer stopped a moment ago can still hold its log handles).
function Read-AllLines([string]$path) {
  if (-not (Test-Path -LiteralPath $path)) { return @() }
  $fs = $null; $sr = $null
  try {
    $fs = [IO.File]::Open($path, [IO.FileMode]::Open, [IO.FileAccess]::Read, [IO.FileShare]'ReadWrite,Delete')
    $sr = New-Object IO.StreamReader($fs, [Text.Encoding]::UTF8)
    return @($sr.ReadToEnd() -split "`r?`n")
  } catch { return @() } finally { if ($sr) { $sr.Dispose() } elseif ($fs) { $fs.Dispose() } }
}
$lines = @()
foreach ($f in @($vo, $ve)) { $lines += @(Read-AllLines $f) }
# The viewer prints '[Replay] EOF at frame N' only with -PauseAtEof; a plain replay ends with '[Replay] Done at frame N
# ... (duration target, frame safety ceiling, or end-of-stream); exiting' (app/OpenGirl.hs, the replay EOF branch).
# Count both as reaching the end (a 'Done' can also be a duration target or the frame ceiling; the summary's eof line
# shows the line itself). Before this, every plain replay was reported NO-EOF, exit 1.
$eof = @($lines | Where-Object { $_ -match '\[Replay\] (EOF|Done) at frame' } | Select-Object -First 1)
$viol = @($lines | Where-Object { $_ -match '\[REPLAY-EGRESS-VIOLATION' })
$miss = @($lines | Where-Object { $_ -match '\[REPLAY-MISS' }).Count
$launchRow = [string](@(Get-Content -LiteralPath $lo -ErrorAction SilentlyContinue | Where-Object { $_ -match '^\[U10-C-LAUNCH\] ' }) | Select-Object -First 1)

$shutDone = @($lines | Where-Object { $_ -match '^\[SHUTDOWN\] complete' }).Count -gt 0
$csvClosed = @($lines | Where-Object { $_.Contains('[SHUTDOWN] step=perf-csv-close ok') }).Count -gt 0
$verdict = 'NO-EOF'; $rc = 1
if ($viol.Count) { $verdict = 'VOID'; $rc = 2 }
elseif ($eof.Count -and ($lrc -eq 0 -or ($PauseAtEof -and $lrc -eq 124) -or $stop -eq 'exit-hang' -or $stop -eq 'shutdown-stuck')) { $verdict = 'EOF'; $rc = 0 }
$stopLine = switch ($stop) {
  'exit-hang' { 'stopped by replay.ps1 (rule A): the viewer printed [SHUTDOWN] complete but its process was still alive ' + $HangGraceSec + ' s later (known viewer exit hang); its Job was closed' }
  'shutdown-stuck' { 'stopped by replay.ps1 (rule A): no [SHUTDOWN] complete ' + $DoneNoShutdownSec + ' s after the Done line; its Job was closed; the viewer had NOT finished closing down, so its last log lines may be missing' }
  'no-grant' { "stopped by replay.ps1 (rule B): this recording can't finish replaying (it has no event-queue grant); use 'Stop at a fixed frame' (-FrameTarget N) to replay it to a fixed frame, or record it again" }
  default { 'none: the viewer exited by itself' + $(if ($lrc -eq 124) { ' (launcher -TimeoutSec)' } else { '' }) }
}
if ($stop -and $leftAlive.Count) { $stopLine += '; ' + $leftAlive.Count + ' viewer process(es) outlived the Job close and were stopped directly' }
$sum = @(
  ('[REPLAY-SUMMARY] capture=' + $capName + ' verdict=' + $verdict + ' launcherExit=' + $lrc + ' sec=' + $sec + ' at=' + (Get-Date -Format 'yyyy-MM-dd HH:mm:ss')),
  ('eof: ' + $(if ($eof.Count) { $eof[0].Trim() } else { 'not reached' })),
  ('stop: ' + $stopLine),
  ('viewer shutdown: ' + $(if ($shutDone) { 'complete ([SHUTDOWN] complete)' } else { 'not completed' }) + '; perf CSV closed by the viewer: ' + $(if ($csvClosed) { 'yes' } else { 'no' })),
  ('egress violations: ' + $viol.Count + $(if ($viol.Count) { ' first: ' + $viol[0].Trim() } else { '' })),
  ('asset misses ([REPLAY-MISS] lines): ' + $miss),
  ('launcher: ' + $(if ($launchRow) { $launchRow } elseif ($stop) { 'no [U10-C-LAUNCH] row (replay.ps1 closed the launcher, see stop)' } else { 'no [U10-C-LAUNCH] row (see launch.txt / launch.err.txt)' })),
  ('perf trace: ' + $(if ($perfPath -and (Test-Path -LiteralPath $perfPath)) { $perfPath } else { 'none written' }))
)
if ($viol.Count -and (@($viol | Where-Object { $_ -match 'process\.create' }).Count)) {
  $sum += 'known issue (open): a startup probe can spawn a helper process when node is on PATH; replay without node on PATH until the fix lands'
}
[IO.File]::WriteAllLines((Join-Path $OutDir 'replay_summary.txt'), [string[]]$sum, (New-Object Text.UTF8Encoding($false)))
foreach ($l in $sum) { Write-Output $l }
Stop-Here $rc
