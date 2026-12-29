# start.ps1 - OpenSuite bootstrap and launcher (Suite.bat and the Start-menu entry run this). PURE ASCII.
#
# TWO MODES, chosen by <suiteRoot>\installed.json (written only by the Suite installer's kit builder):
#   INSTALLED  the signed per-user setup already put everything in place. Nothing is downloaded, cloned or
#              pip-installed: runtime\ (the pinned OpenGirl), qc\ (that tag's prebuilt test exes) and python\ (an
#              embedded Python with the MCP server's packages) are only checked.
#   DEVELOPER  an OpenSuite git checkout:
#              1. download the release assets named in opengirl.lock, verify every sha256, unpack them into runtime\
#                 (a fresh runtime.new\, then swapped in). Nothing unverified is unpacked or run. OpenGirl keeps its
#                 settings, chat history and saved logins in runtime\ too: a new release takes them along.
#              2. the checkout: when this folder is the suite\ of an OpenGirl clone (..\opengirlH.cabal exists), that
#                 clone, and nothing is cloned; otherwise opengirl\, cloned at the pinned tag (that tag only) if it is
#                 missing. An existing checkout is the person's own work and is never pulled, reset or checked out.
#              3. copy the files EXPORT_MANIFEST.txt names (Replay's script, the capture readers) from the checkout,
#                 so the Suite run from source has what a packaged one has. A copy that differs is replaced.
#              4. create .venv\ from requirements.txt (hash-pinned) with the person's Python 3.12+, if present.
# BOTH: write .suite\gates.json (which menu rows may be live), then start runtime\opengirl.exe --suite <root> (no
#       console window; its output goes to .suite\suite.log) and the docked terminal (tools\dock_terminal.ps1).
#
# SWITCHES: -Gates     write gates.json only (the menu's Refresh button runs this)
#           -Text      a numbered console menu from suite_menu.json instead of the window (also used when the runtime
#                      is not ready)
#           -NoLaunch  set up and write gates.json, start nothing
#           -Hold      a start that cannot go on waits to be read (Suite.bat and the Start-menu entry pass it). Without it
#                      this script never waits for a person
# NEVER: stores or reads a credential; pushes anything; runs a downloaded file before its hash matches.
# EXIT: 0 ok; 3 setup problem (opengirl.lock missing or unreadable, an installed Suite's runtime missing); a -Text run passes its action's exit code through.
param([switch]$Gates, [switch]$Text, [switch]$NoLaunch, [switch]$Hold)
$ErrorActionPreference = 'Stop'
# Windows PowerShell 5.1 redraws its progress bar for every block it reads: with the bar the 65 MB runtime took 90 s from
# a server on the same PC, without it 0.3 s. Expand-Archive has the same bar.
$ProgressPreference = 'SilentlyContinue'
$root = $PSScriptRoot
# Write-Host, not Write-Output: Say inside a function must never join its return value ($rt = Ensure-Runtime would turn
# a failed download into a truthy array, and $null = Ensure-Venv swallowed every line it said).
function Say([string]$m) { Write-Host ('[suite] ' + $m) }
# A start that cannot go on must be READ. The Start-menu entry runs this script with a hidden window, and a double-clicked
# Suite.bat closes its console the moment this script ends: so an installed Suite shows a message box, a clone waits for
# Enter. Only with -Hold, and never with -Gates, -NoLaunch or -Text (a script or a console is reading then).
function Show-Stop([string]$m) {
  Say $m
  if (-not $Hold -or $Gates -or $NoLaunch -or $Text) { return }
  if (Test-Path -LiteralPath (Join-Path $root 'installed.json')) {
    try { [void](New-Object -ComObject WScript.Shell).Popup($m, 0, 'OpenSuite could not start', 4112) } catch { }   # 16 stop sign + 4096 on top
  } else { try { [void](Read-Host 'Press Enter to close this window') } catch { } }
}
$state = Join-Path $root '.suite'; New-Item -ItemType Directory -Force -Path $state | Out-Null
$installed = Test-Path -LiteralPath (Join-Path $root 'installed.json')
# Setup writes setup-not-finished.txt before its first change and deletes it when it is done. Its uninstall list has content
# only when everything was copied: then the Suite is whole, and the file is just one that Setup could not delete. This test
# comes before anything that needs another file of the Suite: tools\ is the last folder Setup copies.
if ($installed -and (Test-Path -LiteralPath (Join-Path $root 'setup-not-finished.txt')) -and
    -not @(Get-ChildItem -LiteralPath $root -Filter 'unins000.dat' -File | Where-Object { $_.Length -gt 0 }).Count) {
  Show-Stop ('OpenSuite Setup is still running, or it was stopped before it was done. Wait for it, or run OpenSuite Setup again over this folder: ' + $root); exit 3
}
. (Join-Path $root 'tools\find_claude.ps1')   # Resolve-Claude, for the claude_on_path gate
$lockFile = Join-Path $root 'opengirl.lock'
# [NAME-SCRUB 2026-12-16] a Suite set up before the project rename has the lock under its old name: still read it.
if (-not (Test-Path -LiteralPath $lockFile) -and (Test-Path -LiteralPath (Join-Path $root 'babygirl.lock'))) { $lockFile = Join-Path $root 'babygirl.lock' }
if (-not (Test-Path -LiteralPath $lockFile)) { Show-Stop 'FAIL: opengirl.lock is missing. A Suite release and a clone of the OpenGirl repo both come with one beside start.ps1: restore it (in a clone: git checkout -- suite/opengirl.lock). opengirl.lock.example only shows its shape (see AGENTS.md, Start here)'; exit 3 }
try { $lock = Get-Content -Raw -LiteralPath $lockFile | ConvertFrom-Json } catch { Show-Stop ('FAIL: opengirl.lock is not valid JSON: ' + $_.Exception.Message); exit 3 }
$runtime = Join-Path $root 'runtime'
$exeName = 'opengirl.exe'   # the ONE place that names the viewer's exe file
$runtimeExe = Join-Path $runtime $exeName
# The person's checkout. Developer mode inside an OpenGirl clone (this folder is its suite\): that clone, never a second
# copy of it. Otherwise opengirl\ beside the Suite's files. gates.json carries it (paths.workspaceRoot) to the tools.
$parent = Split-Path -Parent $root
$inClone = (-not $installed) -and [bool]$parent -and (Test-Path -LiteralPath (Join-Path $parent 'opengirlH.cabal') -PathType Leaf)
$work = $(if ($inClone) { $parent } else { Join-Path $root 'opengirl' })

function Get-Sha([string]$p) { (Get-FileHash -Algorithm SHA256 -LiteralPath $p).Hash.ToLowerInvariant() }

function Test-Runtime {
  $stamp = Join-Path $runtime '.pinned_sha'
  return ((Test-Path -LiteralPath $runtimeExe -PathType Leaf) -and (Test-Path -LiteralPath $stamp) -and
          "$(Get-Content -LiteralPath $stamp -TotalCount 1)".Trim() -eq [string]$lock.sha)
}

# OpenGirl saves its settings, chat and IM history, notes and saved logins beside its exe, in runtime\. A new release must
# take them along. Two steps, so a stop at any point loses nothing:
#   Copy-PersonFiles   BEFORE the swap: every file of runtime\ that the new release does not have is COPIED into it. Left
#                      out: what a release puts there by kind (exe and dll files, shaders\, the shipped panel layouts) and
#                      the big folders below. imgui.ini (window places) and ellie-providers.json: the person's copy wins.
#   Complete-Swap      AFTER the swap: cache\, hudcache\ and logs\ are MOVED over (they can be gigabytes), then
#                      runtime.old\ goes, after one more look for a file that runtime\ lacks. It also finishes, or takes
#                      back, a swap that was cut short.
# Two starts at once take turns (.suite\start.lock).
$bigDirs = @('cache', 'hudcache', 'logs')
function Copy-PersonFiles([string]$from, [string]$to, [switch]$OnlyMissing) {
  $base = (Get-Item -LiteralPath $from -Force).FullName.TrimEnd('\'); $n = 0
  foreach ($top in @(Get-ChildItem -LiteralPath $base -Force)) {
    if ($top.PSIsContainer -and (@($bigDirs + 'shaders') -contains $top.Name)) { continue }
    $files = $(if ($top.PSIsContainer) { @(Get-ChildItem -LiteralPath $top.FullName -Recurse -File -Force) } else { @($top) })
    foreach ($f in $files) {
      $rel = $f.FullName.Substring($base.Length + 1)
      if ($rel -eq '.pinned_sha' -or $rel -match '^[^\\]+\.(exe|dll)$' -or $rel -match '^config\\panel_layout_[^\\]*\.ini$') { continue }
      $d = Join-Path $to $rel
      if ((Test-Path -LiteralPath $d) -and ($OnlyMissing -or @('imgui.ini', 'ellie-providers.json') -notcontains $rel)) { continue }
      try {
        New-Item -ItemType Directory -Force -Path (Split-Path -Parent $d) | Out-Null
        Copy-Item -LiteralPath $f.FullName -Destination $d -Force
      } catch { throw ('runtime\' + $rel + ': ' + $_.Exception.Message) }
      $n++
    }
  }
  return $n
}
# A virus scanner or an indexer can hold a new folder for a moment: a few tries.
function Rename-Folder([string]$path, [string]$name) {
  for ($i = 1; ; $i++) { try { Rename-Item -LiteralPath $path -NewName $name; return } catch { if ($i -ge 6) { throw }; Start-Sleep -Milliseconds 500 } }
}
function Complete-Swap {
  $old = Join-Path $root 'runtime.old'
  if (-not (Test-Path -LiteralPath $old)) { return }
  if (-not (Test-Path -LiteralPath $runtime)) { Rename-Folder $old 'runtime'; return }
  foreach ($n in $bigDirs) {
    $s = Join-Path $old $n; $d = Join-Path $runtime $n
    if (-not (Test-Path -LiteralPath $s)) { continue }
    if ((Test-Path -LiteralPath $d) -and -not @(Get-ChildItem -LiteralPath $d -Force | Select-Object -First 1).Count) { Remove-Item -LiteralPath $d -Force }
    if (-not (Test-Path -LiteralPath $d)) { Move-Item -LiteralPath $s -Destination $d; continue }
    foreach ($f in @(Get-ChildItem -LiteralPath $s -Recurse -File -Force)) {   # both have files: add the ones that are missing
      $t = Join-Path $d $f.FullName.Substring($s.Length + 1)
      if (Test-Path -LiteralPath $t) { continue }
      New-Item -ItemType Directory -Force -Path (Split-Path -Parent $t) | Out-Null
      Move-Item -LiteralPath $f.FullName -Destination $t
    }
  }
  $null = Copy-PersonFiles $old $runtime -OnlyMissing   # nothing goes with runtime.old\ that runtime\ does not have
  Remove-Item -Recurse -Force -LiteralPath $old
}

# $null after 10 minutes. The caller closes it.
function Get-Turn {
  for ($i = 0; ; $i++) {
    try { return [IO.File]::Open((Join-Path $state 'start.lock'), 'OpenOrCreate', 'ReadWrite', 'None') } catch {
      if ($i -eq 0) { Say 'another start of this Suite is still setting it up; waiting for it' }
      if ($i -ge 600) { Say 'FAIL: the other start did not finish in 10 minutes'; return $null }
      Start-Sleep -Seconds 1
    }
  }
}
function Ensure-Runtime {
  if ($installed -or ((Test-Runtime) -and -not (Test-Path -LiteralPath (Join-Path $root 'runtime.old')))) { return (Update-Runtime) }
  $turn = Get-Turn
  if (-not $turn) { return $false }
  try { return (Update-Runtime) } finally { $turn.Close() }
}
function Update-Runtime {
  if (-not $installed) {
    try { Complete-Swap } catch { Say ('runtime.old\ could not be put away: ' + $_.Exception.Message + ' Close OpenGirl, then start the Suite again') }
    # runtime.old\ is then the person's only copy: no new release goes in before it is back.
    if ((Test-Path -LiteralPath (Join-Path $root 'runtime.old')) -and -not (Test-Path -LiteralPath $runtime)) { return $false }
  }
  if (Test-Runtime) { return $true }
  if ($installed) { Say 'the installed OpenGirl runtime is missing or does not match opengirl.lock: repair or reinstall the Suite'; return $false }
  $dl = Join-Path $state 'dl'; New-Item -ItemType Directory -Force -Path $dl | Out-Null
  foreach ($a in $lock.assets.PSObject.Properties) {
    if ($a.Name -notmatch '^[A-Za-z0-9._+-]+$') { Say ('FAIL: opengirl.lock names an unsafe asset file: ' + $a.Name); return $false }
    $f = Join-Path $dl $a.Name
    $want = ([string]$a.Value).ToLowerInvariant()
    if (-not (Test-Path -LiteralPath $f) -or (Get-Sha $f) -ne $want) {
      Say ('downloading ' + $a.Name + ' from ' + $lock.release_base)
      Say '  once per release; no progress is shown, and on a slow line it can take some minutes'
      try { Invoke-WebRequest -UseBasicParsing -Uri ($lock.release_base.TrimEnd('/') + '/' + $a.Name) -OutFile $f }
      catch { Say ('FAIL: could not download ' + $a.Name + ': ' + $_.Exception.Message); return $false }
    }
    $h = Get-Sha $f
    if ($h -ne $want) { Say ('FAIL: ' + $a.Name + ' sha256 ' + $h + ' does not match opengirl.lock; nothing unpacked'); return $false }
  }
  $new = Join-Path $root 'runtime.new'
  if (Test-Path -LiteralPath $new) { Remove-Item -Recurse -Force -LiteralPath $new }
  New-Item -ItemType Directory -Force -Path $new | Out-Null
  foreach ($a in $lock.assets.PSObject.Properties) {
    $f = Join-Path $dl $a.Name
    if ($a.Name -like '*.zip') { Expand-Archive -LiteralPath $f -DestinationPath $new -Force } else { Copy-Item -LiteralPath $f -Destination $new }
  }
  if (-not (Test-Path -LiteralPath (Join-Path $new $exeName) -PathType Leaf)) { Say ('FAIL: the release assets hold no ' + $exeName + '; runtime\ left as it was'); return $false }
  Set-Content -LiteralPath (Join-Path $new '.pinned_sha') -Value $lock.sha -Encoding ascii
  if (Test-Path -LiteralPath $runtime) {
    if (Test-Path -LiteralPath (Join-Path $root 'runtime.old')) { Say 'FAIL: runtime.old\ from an earlier update is still there; runtime\ left as it was. Close OpenGirl, then start the Suite again'; return $false }
    try {
      $kept = Copy-PersonFiles $runtime $new
      Rename-Folder $runtime 'runtime.old'
    } catch { Say ('FAIL: the earlier OpenGirl could not be replaced: ' + $_.Exception.Message + ' runtime\ left as it was. If OpenGirl is running, close it; a file named here can also be moved away. Then start the Suite again'); return $false }
    Say ('your OpenGirl settings, chat history and saved logins came along (' + $kept + ' files)')
  }
  try { Rename-Folder $new 'runtime' } catch {
    Say ('FAIL: the new OpenGirl could not be put in place: ' + $_.Exception.Message + ' Start the Suite again')
    if (Test-Path -LiteralPath (Join-Path $root 'runtime.old')) {
      try { Complete-Swap; Say 'the earlier OpenGirl is back, with your files' } catch { Say ('runtime.old\ holds your OpenGirl files; the next start puts it back: ' + $_.Exception.Message) }
    }
    return $false
  }
  try { Complete-Swap } catch { Say ('runtime.old\ could not be put away yet: ' + $_.Exception.Message + ' The next start tries again') }
  Say ('runtime ready: pinned ' + $lock.tag + ' (' + ([string]$lock.sha).Substring(0, 9) + ')')
  return $true
}

function Ensure-Workspace {
  if (Test-Path -LiteralPath (Join-Path $work 'opengirlH.cabal')) { return $true }
  if ($installed) { return $false }   # "Set up for development" (a later menu step) makes the checkout; start never does
  if (Test-Path -LiteralPath $work) { Say 'opengirl\ exists but is not an OpenGirl checkout: left as it is. Rename or delete it, then start the Suite again to get the source'; return $false }
  if (-not (Get-Command git -ErrorAction SilentlyContinue)) { Say 'git is not installed: install Git for Windows (https://git-scm.com/download/win), then run Suite.bat again'; return $false }
  $turn = Get-Turn   # two clones at once would delete each other's opengirl.part
  if (-not $turn) { return $false }
  try { return (Get-Source) } finally { $turn.Close() }
}
function Get-Source {
  if (Test-Path -LiteralPath $work) { return (Test-Path -LiteralPath (Join-Path $work 'opengirlH.cabal')) }   # the start we waited for made it
  # Into opengirl.part first: a window closed halfway would else leave an opengirl\ that no later start repairs. A clone that
  # is whole gets a note with its tag inside .git: when only the rename failed, the next start does not download it again.
  $part = $work + '.part'
  $whole = Join-Path $part '.git\suite_clone_whole'
  if (-not ((Test-Path -LiteralPath $whole) -and "$(Get-Content -LiteralPath $whole -TotalCount 1)".Trim() -eq [string]$lock.tag)) {
    if (Test-Path -LiteralPath $part) {
      try { Remove-Item -LiteralPath $part -Recurse -Force } catch { Say ('opengirl.part, left by a start that was stopped, could not be deleted: ' + $_.Exception.Message + ' Close the program that uses it and start the Suite again'); return $false }
    }
    Say ('cloning OpenGirl ' + $lock.tag + ' into opengirl\ ...')
    $ea = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
    # --single-branch: the pinned tag's history only, not every branch of the source repo.
    try { & git clone --single-branch --branch $lock.tag $lock.repo $part 2>&1 | Out-Host; $rc = $LASTEXITCODE } finally { $ErrorActionPreference = $ea }
    if ($rc -ne 0) { return $false }
    Set-Content -LiteralPath $whole -Value $lock.tag -Encoding ascii -ErrorAction SilentlyContinue
  }
  try { Rename-Folder $part (Split-Path -Leaf $work); return $true } catch { Say ('could not rename opengirl.part to opengirl: ' + $_.Exception.Message + ' Close the program that uses it and start the Suite again'); return $false }
}

# Developer mode: copy the files EXPORT_MANIFEST.txt names ("<path in the checkout> -> <path in the Suite>") from the
# checkout. "[kit]" lines are the packaged Suite's only. A copy equal to its source is left alone; one that differs is
# replaced (never edit a copy: suite\.gitignore keeps them out of git). A path that leaves its folder is refused.
function Sync-Manifest {
  if ($installed -or -not (Test-Path -LiteralPath (Join-Path $work 'opengirlH.cabal'))) { return }
  $mf = Join-Path $root 'EXPORT_MANIFEST.txt'
  if (-not (Test-Path -LiteralPath $mf -PathType Leaf)) { return }
  $copied = 0; $missing = @()
  foreach ($line in @(Get-Content -LiteralPath $mf)) {
    if ($line -notmatch '^\s*([^#\s]\S*)\s*->\s*(\S+)\s*(\[kit\])?\s*$') { continue }
    if ($Matches[3]) { continue }
    $src = $Matches[1]; $dst = $Matches[2]
    $s = [IO.Path]::GetFullPath((Join-Path $work $src)); $d = [IO.Path]::GetFullPath((Join-Path $root $dst))
    if (-not $s.StartsWith($work.TrimEnd('\') + '\', [StringComparison]::OrdinalIgnoreCase) -or
        -not $d.StartsWith($root.TrimEnd('\') + '\', [StringComparison]::OrdinalIgnoreCase)) {
      Say ('REFUSED: EXPORT_MANIFEST.txt line leaves its folder: ' + $line.Trim()); continue
    }
    if (-not (Test-Path -LiteralPath $s -PathType Leaf)) { $missing += $src; continue }
    if ((Test-Path -LiteralPath $d -PathType Leaf) -and (Get-Sha $s) -eq (Get-Sha $d)) { continue }
    try {
      New-Item -ItemType Directory -Force -Path (Split-Path -Parent $d) | Out-Null
      Copy-Item -Force -LiteralPath $s -Destination $d
      $copied++
    } catch { Say ('could not copy ' + $src + ': ' + $_.Exception.Message) }
  }
  if ($copied) { Say ('copied ' + $copied + ' file(s) from the checkout (EXPORT_MANIFEST.txt)') }
  if ($missing.Count) { Say ('not in the checkout, so not copied: ' + ($missing -join ', ')) }
}

function Get-McpPython {
  foreach ($p in @((Join-Path $root 'python\python.exe'), (Join-Path $root '.venv\Scripts\python.exe'))) {
    if (Test-Path -LiteralPath $p -PathType Leaf) { return $p }
  }
  return ''
}

function Ensure-Venv {
  if (Get-McpPython) { return $true }
  if ($installed) { Say 'the embedded Python for the MCP server is missing: the Suite tools for Claude Code stay off'; return $false }
  $base = @()
  foreach ($c in @('py', 'python')) {
    $cmd = Get-Command $c -ErrorAction SilentlyContinue
    if (-not $cmd) { continue }
    $pre = @(); if ($c -eq 'py') { $pre = @('-3') }
    $v = ''
    # No double quotes in the snippet: Windows PowerShell 5.1 strips them from native arguments.
    try { $v = [string](& $cmd.Source @pre -c 'import sys;print(*sys.version_info[:2],sep=chr(46))' 2>$null) } catch { }
    if ("$v".Trim() -match '^3\.(\d+)$' -and [int]$Matches[1] -ge 12) { $base = @($cmd.Source) + $pre; break }
  }
  if (-not $base.Count) { Say 'Python 3.12+ not found: the Suite tools for Claude Code (MCP) stay off; everything else works'; return $false }
  $ea = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
  try {
    $pre = @(); if ($base.Count -gt 1) { $pre = $base[1..($base.Count - 1)] }
    Say 'setting up the Suite tools for Claude Code (a Python venv from the hash-pinned requirements.txt) ...'
    & $base[0] @pre -m venv (Join-Path $root '.venv') 2>&1 | Out-Host
    $py = Join-Path $root '.venv\Scripts\python.exe'
    $ok = $false
    if (Test-Path -LiteralPath $py -PathType Leaf) {
      & $py -m pip install --disable-pip-version-check --require-hashes -r (Join-Path $root 'requirements.txt') 2>&1 | Out-Host
      $ok = ($LASTEXITCODE -eq 0)
    }
  } finally { $ErrorActionPreference = $ea }
  if (-not $ok) { Say 'the MCP packages did not install: the Suite tools for Claude Code stay off (delete .venv\ to retry)' }
  return $ok
}

function Write-Gates {
  $rt = Test-Runtime
  $ws = Test-Path -LiteralPath (Join-Path $work 'opengirlH.cabal')
  $cabal = Get-Command cabal -ErrorAction SilentlyContinue
  $wsExe = ''
  if ($ws -and $cabal) {
    Push-Location -LiteralPath $work
    $ea = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
    try { $wsExe = [string](@(& $cabal.Source list-bin exe:opengirl 2>$null) | Select-Object -Last 1) } catch { } finally { $ErrorActionPreference = $ea; Pop-Location }
    $wsExe = "$wsExe".Trim()   # an empty pipeline leaves $null on Windows PowerShell 5.1 (unbuilt checkout)
  }
  $ghcOk = $false
  $ghc = Get-Command ghc -ErrorAction SilentlyContinue
  if ($ghc) { try { $ghcOk = (([string](& $ghc.Source --numeric-version)).Trim() -eq '9.12.2') } catch { } }
  $toolchain = [bool]($ghcOk -and $cabal)
  $qcPre = Test-Path -LiteralPath (Join-Path $root 'qc\properties.exe') -PathType Leaf
  # Wine writes its own registry key on every prefix. Under Wine a recording could not be sealed (DPAPI is only
  # imitated there), so recording is off and the menu says so. Play is unaffected.
  $wine = (Test-Path -LiteralPath 'HKLM:\Software\Wine') -or (Test-Path -LiteralPath 'HKCU:\Software\Wine')
  $g = [ordered]@{
    gates = [ordered]@{
      runtime_ok       = [bool]$rt
      workspace_ok     = [bool]$ws
      workspace_built  = [bool]($wsExe -and (Test-Path -LiteralPath $wsExe -PathType Leaf))
      record_supported = [bool]($rt -and $lock.features -and $lock.features.record_supported)
      record_platform_ok = [bool](-not $wine)
      qc_prebuilt      = [bool]$qcPre
      toolchain_ok     = $toolchain
      qc_ready         = [bool]($qcPre -or ($ws -and $toolchain))
      claude_on_path   = [bool](Resolve-Claude)   # tools\find_claude.ps1: also sees an install newer than this PATH
      mcp_ok           = [bool]((Get-McpPython) -and (Test-Path -LiteralPath (Join-Path $root 'tools\mcp\suite_mcp.py')))
    }
    paths = [ordered]@{ runtimeExe = $runtimeExe; workspaceExe = $wsExe; workspaceRoot = $work }
    mode  = $(if ($installed) { 'installed' } else { 'developer' })
    at    = (Get-Date).ToString('s')
  }
  [IO.File]::WriteAllText((Join-Path $state 'gates.json'), ($g | ConvertTo-Json -Depth 4), (New-Object Text.UTF8Encoding($false)))
  return $g
}
function Format-Gates($g) { return (($g.gates.GetEnumerator() | ForEach-Object { $_.Key + '=' + $_.Value }) -join ' ') }

if ($Gates) { $g = Write-Gates; Say ('gates written (' + $g.mode + '): ' + (Format-Gates $g)); exit 0 }
$rt = Ensure-Runtime
if ($rt) {
  Say ('the OpenGirl this Suite runs: ' + $lock.tag + ', prebuilt (named in opengirl.lock)' +
       $(if ($inClone) { '. Your clone''s own code runs only after you build it: Run my build' } else { '' }))
} elseif ($installed -and -not ($NoLaunch -or $Text)) {
  # No console menu here: the Start-menu entry's window is hidden, and nobody would see it wait for a number.
  Show-Stop ('The OpenGirl that came with OpenSuite is missing or damaged. Run OpenSuite Setup again over this folder: ' + $root +
             "`n`nIt puts back the Suite's own files and asks before it touches your source folder. Your recordings and results stay.")
  exit 3
}
$null = Ensure-Workspace
Sync-Manifest
$null = Ensure-Venv
$g = Write-Gates
if ($NoLaunch) { Say ('gates (' + $g.mode + '): ' + (Format-Gates $g)); exit 0 }   # a person needs none of this (.suite\gates.json has it)

# The console menu: the same rows and gates as the window. It asks for a number, so a caller that said neither -Text nor
# -Hold does not get it.
if (-not $rt -and -not $Text -and -not $Hold) { Say 'FAIL: the pinned OpenGirl is not ready (see above)'; exit 3 }
if ($Text -or -not $rt) {
  if (-not $rt) { Say 'the pinned runtime is not ready, so here is the console menu' }
  $menu = Get-Content -Raw -LiteralPath (Join-Path $root 'suite_menu.json') | ConvertFrom-Json
  Write-Output ''; Write-Output $menu.honest_line; Write-Output ''
  $live = @(); $n = 0
  foreach ($s in $menu.sections) {
    Write-Output ('== ' + $s.title)
    foreach ($r in $s.rows) {
      $ok = ($r.state -eq 'live') -and $r.action -and -not (@($r.gates | Where-Object { -not $g.gates[$_] }).Count)
      if ($ok) { $n++; $live += $r; Write-Output ('  ' + $n + ') ' + $r.label + ' - ' + $r.line) }
      else { Write-Output ('     ' + $r.label + ' - ' + $(if ($r.greyed_text) { $r.greyed_text } else { $menu.default_greyed_text })) }
    }
  }
  # Toggles: a letter each; state in .suite\settings.json, a missing key = the toggle's default.
  $setPath = Join-Path $root '.suite\settings.json'
  $set = @{}
  try { (Get-Content -Raw -LiteralPath $setPath -ErrorAction Stop | ConvertFrom-Json).PSObject.Properties | ForEach-Object { $set[$_.Name] = $_.Value } } catch { }
  $tg = @(foreach ($s in $menu.sections) { @($s.toggles) | Where-Object { $_ } })
  $letters = 'RSTUVW'
  function Show-Toggles {
    for ($k = 0; $k -lt [Math]::Min($tg.Count, $letters.Length); $k++) {
      $on = $(if ($set.ContainsKey($tg[$k].id)) { [bool]$set[$tg[$k].id] } else { [bool]$tg[$k].default })
      Write-Output ('  ' + $letters[$k] + ') [' + $(if ($on) { 'on' } else { 'off' }) + '] ' + $tg[$k].label + ' - ' + $tg[$k].line)
    }
  }
  if ($tg.Count) { Write-Output '== Settings'; Show-Toggles }
  # N = "New here? Ask Claude" (the big button's own action with -Command start-here, no animation).
  $sh = $menu.start_here
  if ($sh) { Write-Output ''; Write-Output ('  N) ' + $sh.label + ' - ' + $sh.line) }
  while ($true) {
    $pick = Read-Host ('Number to run' + $(if ($tg.Count) { ', a letter to switch a setting' } else { '' }) + $(if ($sh) { ', N if you are new here' } else { '' }) + ' (Enter to quit)')
    if ($sh -and $pick -and $pick.Trim().ToUpper() -eq 'N') { break }
    $li =$(if ($pick -and $pick.Trim().Length -eq 1) { $letters.IndexOf($pick.Trim().ToUpper()) } else { -1 })
    if ($li -lt 0 -or $li -ge $tg.Count) { break }
    $id = [string]$tg[$li].id
    $on = $(if ($set.ContainsKey($id)) { [bool]$set[$id] } else { [bool]$tg[$li].default })
    $set[$id] = -not $on
    New-Item -ItemType Directory -Force -Path (Split-Path -Parent $setPath) | Out-Null
    Set-Content -LiteralPath ($setPath + '.tmp') -Value ($set | ConvertTo-Json -Compress) -Encoding ascii
    Move-Item -Force -LiteralPath ($setPath + '.tmp') -Destination $setPath
    Show-Toggles
  }
  # N: the row named by start_here.presses runs as if picked, with -Command <command> appended. When exactly its
  # when_gate_false gate is off (Claude Code not installed), that action runs instead (the installer passes it on).
  $extra = @()
  if ($sh -and $pick -and $pick.Trim().ToUpper() -eq 'N') {
    $pr = @(foreach ($s in $menu.sections) { @($s.rows) | Where-Object { $_.id -eq $sh.presses } }) | Select-Object -First 1
    $grey = $(if ($pr -and $pr.greyed_text) { $pr.greyed_text } else { $menu.default_greyed_text })
    if (-not $pr -or $pr.state -ne 'live') { Say ($sh.label + ': ' + $grey); exit 0 }
    $off = @($pr.gates | Where-Object { -not $g.gates[$_] })
    if ($off.Count -eq 1 -and $pr.when_gate_false -and $pr.when_gate_false.gate -eq $off[0]) { $pr = $pr.when_gate_false }
    elseif ($off.Count) { Say ($sh.label + ': ' + $grey); exit 0 }
    $live = @($pr); $pick = '1'; $extra = @('-Command', [string]$sh.command)
  }
  if ($pick -notmatch '^\d+$' -or [int]$pick -lt 1 -or [int]$pick -gt $live.Count) { exit 0 }
  $r = $live[[int]$pick - 1]
  $sp = [IO.Path]::GetFullPath((Join-Path $root $r.action.script))
  if (-not $sp.StartsWith($root.TrimEnd('\') + '\', [StringComparison]::OrdinalIgnoreCase) -or $sp -notlike '*.ps1') { Say 'REFUSED: that action is not a Suite script'; exit 3 }
  $picked = ''
  if ($r.action.pick) {
    $dir = ([string]$r.action.pick.start_dir).Replace('${suiteRoot}', $root)
    $newest = @(Get-ChildItem -LiteralPath $dir -Filter $r.action.pick.filter -File -ErrorAction SilentlyContinue | Sort-Object LastWriteTime -Descending | Select-Object -First 1)
    $def = $(if ($newest.Count) { $newest[0].FullName } else { '' })
    $in = Read-Host ('File (' + $r.action.pick.filter + ')' + $(if ($def) { ', Enter = ' + $def } else { '' }))
    $picked = $(if ($in) { $in.Trim('"', ' ') } else { $def })
    if (-not $picked) { Say 'nothing picked'; exit 0 }
  }
  $sub = @{ '${suiteRoot}' = $root; '${workspaceRoot}' = $work; '${runtimeExe}' = [string]$g.paths.runtimeExe
            '${workspaceExe}' = [string]$g.paths.workspaceExe; '${picked}' = $picked; '${winRect}' = ''; '${reserveBottom}' = '' }
  $in = @($r.action.args | ForEach-Object { $v = [string]$_; foreach ($k in $sub.Keys) { $v = $v.Replace($k, $sub[$k]) }; $v })
  # A "-Flag value" pair whose value came out empty is dropped whole (PowerShell 5.1 drops empty native args, which
  # would hand the flag the NEXT argument as its value).
  $argv = @(); $i = 0
  while ($i -lt $in.Count) {
    if ($in[$i] -like '-*' -and ($i + 1) -lt $in.Count -and $in[$i + 1] -notlike '-*' -and -not $in[$i + 1]) { $i += 2; continue }
    if ($in[$i]) { $argv += $in[$i] }
    $i++
  }
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -File $sp @argv @extra
  exit $LASTEXITCODE
}
Say 'starting the Suite menu ...'
# The menu is a console program: started plainly it brings a black console window along. So it starts through cmd.exe
# with NO window (CreateNoWindow; not a hidden-window start, which could hide the menu's own window too), and what it
# prints goes to .suite\suite.log: one "[SUITE] row=... started / exit=N" line per button. cmd.exe keeps that file to
# itself while the menu runs, so the scripts write their own lines to .suite\suite_scripts.log.
$log = Join-Path $state 'suite.log'
foreach ($f in @($log, (Join-Path $state 'suite_scripts.log'))) {
  try { if ((Test-Path -LiteralPath $f -PathType Leaf) -and (Get-Item -LiteralPath $f).Length -gt 1MB) { Move-Item -Force -LiteralPath $f -Destination ($f + '.old') } } catch { }
}
# The Suite keeps its OWN window-layout file. Without this the menu (and every OpenGirl it starts: they inherit it)
# would rewrite %LOCALAPPDATA%\OpenGirl\imgui_panels.ini, the layout of the person's everyday OpenGirl. A value the
# person set themselves is left alone.
if (-not $env:OPENGIRL_IMGUI_INI) { $env:OPENGIRL_IMGUI_INI = Join-Path $state 'imgui_panels.ini' }
$started = $false
if ($root -notmatch '[%"]' -and $env:ComSpec) {
  try {
    $psi = New-Object Diagnostics.ProcessStartInfo
    $psi.FileName = $env:ComSpec
    $psi.Arguments = '/d /s /c ""' + $runtimeExe + '" --suite "' + $root + '" >> "' + $log + '" 2>&1"'
    $psi.WorkingDirectory = $runtime
    $psi.UseShellExecute = $false
    $psi.CreateNoWindow = $true
    [void][Diagnostics.Process]::Start($psi)
    $started = $true
  } catch { Say ('could not start the menu without a console window (' + $_.Exception.Message + '); starting it plainly') }
}
if (-not $started) { Start-Process -FilePath $runtimeExe -WorkingDirectory $runtime -ArgumentList @('--suite', ('"' + $root + '"')) }
# The docked terminal (tools\dock_terminal.ps1): a console in the menu's bottom strip, where Claude Code runs. It finds
# the menu's window by itself and closes with it. Its client has no window of its own either.
try {
  $psi = New-Object Diagnostics.ProcessStartInfo
  $psi.FileName = Join-Path $env:SystemRoot 'System32\WindowsPowerShell\v1.0\powershell.exe'
  $psi.Arguments = '-NoProfile -ExecutionPolicy Bypass -File "' + (Join-Path $root 'tools\dock_terminal.ps1') + '"'
  $psi.WorkingDirectory = $root
  $psi.UseShellExecute = $false
  $psi.CreateNoWindow = $true
  [void][Diagnostics.Process]::Start($psi)
} catch { Say ('the docked terminal did not start (' + $_.Exception.Message + '); the Claude buttons open a window instead') }
exit 0
