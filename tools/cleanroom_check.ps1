# cleanroom_check.ps1 - block LL/Firestorm source-derived material from entering opengirl commits.
#
# WHY THIS EXISTS
# 2026-08-21: an agent relayed reference-viewer internals across the clean-room line - internal
# symbol and function names passed from the side that builds the comparison tool to the side that
# writes opengirl code, and into commits. That is why this check exists. The rule: one party may
# modify a reference viewer to build the comparison tool; a SEPARATE party does the clean-room work
# on opengirl; they exchange measurements and data, never implementation detail.
#
# ⚠ READ THIS BEFORE TRUSTING IT. What it does and does not do:
#   CATCHES  - newly ADDED lines in staged files, and the commit message, containing LL/Firestorm
#              source symbols, LL source filenames, or licence headers.
#   MISSES   - chat messages, voice, agent-to-agent messages. THE RELAY PATH THAT ACTUALLY FAILED
#              ON 2026-08-21 IS NOT COVERED BY THIS HOOK AND CANNOT BE. That part is still
#              discipline, not mechanism. Do not let this script's existence imply otherwise.
#   MISSES   - paraphrased internal logic with no symbol names. A description of how another
#              viewer works internally is just as much a breach and reads as ordinary prose.
#   PER-CLONE - git hooks are NOT shared by git. Installing this on one machine protects that
#              machine only. `tools/install_cleanroom_hook.ps1` installs it; every clone needs it.
#
# It checks only ADDED lines, so existing history and the audit documents do not trip it.
#
# Usage (from the clone root):
#   powershell -File tools/cleanroom_check.ps1              # check staged diff + message
#   powershell -File tools/cleanroom_check.ps1 -Path a.md   # check specific files
#   powershell -File tools/cleanroom_check.ps1 -SelfTest    # prove it fires
#
# Override, for legitimate cases (the exposure audit itself, policy docs quoting a symbol):
#   put  CLEANROOM-OK: <reason>  in the commit message. It is recorded, not silent.

param(
  [string[]] $Path,
  [switch]   $SelfTest,
  [string]   $MessageFile
)

$ErrorActionPreference = 'Stop'

# LL/Firestorm source fingerprints. Deliberately narrow: these are symbols that only appear if
# someone has been reading that source. Generic words are excluded to keep false positives near zero,
# which matters because a checker that cries wolf gets bypassed.
$PATTERNS = @(
  'LL[A-Z][A-Za-z0-9_]{2,}::',            # LLFoo::bar - qualified LL symbol
  '\bLLVO[A-Z][A-Za-z0-9_]+',             # LLVOAvatar, LLVOVolume
  '\bLLMeshRepo[A-Za-z0-9_]*',
  '\bLLVolume[A-Za-z0-9_]*',
  '\bLLDrawable[A-Za-z0-9_]*',
  '\bLLFace[A-Za-z0-9_]*\b',
  '\bLLViewer[A-Z][A-Za-z0-9_]+',
  '\bll[a-z]+\.(cpp|h)\b',                # llvoavatar.cpp
  'Copyright \(C\) .*Linden Research',
  'GNU Lesser General Public License',
  '\bmLOD\b', '\bavailable_lod\b', '\bloadMeshLOD\b', '\bgetDetail\(\)'
)

function Scan-Text([string]$text, [string]$label) {
  $hits = @()
  if (-not $text) { return $hits }
  foreach ($p in $PATTERNS) {
    foreach ($m in ([regex]$p).Matches($text)) {
      $hits += [pscustomobject]@{ Where = $label; Pattern = $p; Match = $m.Value }
    }
  }
  return $hits
}

# RAW GIT BYTES (12-01). PS 5.1 decodes a native command's stdout through
# [Console]::OutputEncoding. Under a non-UTF-8 console (cp437 in some background sessions) every non-ASCII byte was mangled:
#  - the -Path base (`git show | Set-Content -Encoding utf8`) stopped matching the working file, so every non-ASCII
#    line read as NEW: master engine/texture_manager.cpp gave 122 lines, one of them carrying a pre-existing
#    fingerprint = a false refusal. (Set-Content utf8 in PS 5.1 also wrote a BOM, so line 1 always read as new.)
#  - the scanned text itself: a non-ASCII char decoded as cp437 LETTERS glues onto a following token, so a \b
#    pattern misses it (U+2014 + an LL filename: 0 hits under cp437, 1 under UTF-8) = a false PASS.
# So git's stdout is read as bytes: the base is written byte-exact and diff text is decoded as UTF-8, whatever the console.
function Invoke-GitBytes([string[]]$GitArgs) {
  $psi = New-Object System.Diagnostics.ProcessStartInfo
  $psi.FileName = 'git'
  # Forward slashes: git takes them, and a quoted arg ending in a backslash would escape its own closing quote.
  $psi.Arguments = (@($GitArgs | ForEach-Object { '"' + $_.Replace('\', '/') + '"' })) -join ' '
  $psi.UseShellExecute = $false
  $psi.RedirectStandardOutput = $true
  $psi.RedirectStandardError = $true   # benign notices (CRLF warnings) stay off the console; read async = no deadlock
  $p = [System.Diagnostics.Process]::Start($psi)
  $errTask = $p.StandardError.ReadToEndAsync()
  $ms = New-Object System.IO.MemoryStream
  $p.StandardOutput.BaseStream.CopyTo($ms)
  $p.WaitForExit()
  $script:GitRc = $p.ExitCode
  $script:GitErr = $errTask.Result
  return , $ms.ToArray()   # the comma keeps PS from unrolling the byte[]
}

function Get-AddedText([byte[]]$DiffBytes) {
  $lines = [System.Text.Encoding]::UTF8.GetString($DiffBytes) -split "`n"
  return (($lines | Where-Object { $_ -match '^\+' -and $_ -notmatch '^\+\+\+' }) -join "`n")
}

# Lines of $File that are new vs $BaseRef:$Rel.
function Get-PathAddedText([string]$RepoDir, [string]$Rel, [string]$File, [string]$BaseRef) {
  $base = Join-Path $env:TEMP ('crbase_' + [System.Guid]::NewGuid().ToString('N'))
  try {
    [System.IO.File]::WriteAllBytes($base, (Invoke-GitBytes @('-C', $RepoDir, 'cat-file', 'blob', ($BaseRef + ':' + $Rel))))
    # Fail closed: an unreadable blob leaves an empty base, so the whole file counts as new.
    if ($script:GitRc -ne 0) { Write-Host ('cleanroom_check: cannot read ' + $BaseRef + ':' + $Rel + ' (git rc ' + $script:GitRc + ') - whole file scanned') }
    # --ignore-cr-at-eol: the raw blob is LF and an autocrlf checkout is CRLF. --no-index normalizes EOL only when
    # core.autocrlf is set (tested 12-01, git 2.54: autocrlf=false -> every line new), so do not lean on the config.
    $d = Invoke-GitBytes @('-C', $RepoDir, 'diff', '--no-index', '--ignore-cr-at-eol', '--unified=0', '--', $base, $File)
    return (Get-AddedText $d)
  } finally {
    Remove-Item -LiteralPath $base -ErrorAction SilentlyContinue
  }
}

function Get-StagedAddedText([string]$RepoDir) {
  return (Get-AddedText (Invoke-GitBytes @('-C', $RepoDir, 'diff', '--cached', '--unified=0')))
}

if ($SelfTest) {
  Write-Host 'SELF-TEST - the checker must FIND these and must NOT find the clean line.'
  $bad  = 'the fix is in LLVOVolume::getLOD() which reads mLOD'
  $bad2 = 'derived from llvoavatar.cpp'
  $ok   = 'the capture shows 17 of 17 objects submitted at high detail'
  # @() matters: PowerShell 5.1 unrolls a single-element return, and a bare PSCustomObject has no
  # .Count - so a one-hit result reads as blank and the test reports a false failure. Found by the
  # self-test failing on its own second case, which is the point of having one.
  $h1 = @(Scan-Text $bad  'dirty1')
  $h2 = @(Scan-Text $bad2 'dirty2')
  $h3 = @(Scan-Text $ok   'clean')
  "  dirty1 hits: $($h1.Count)  (expect > 0)"
  "  dirty2 hits: $($h2.Count)  (expect > 0)"
  "  clean  hits: $($h3.Count)  (expect 0)"
  $memOk = ($h1.Count -gt 0 -and $h2.Count -gt 0 -and $h3.Count -eq 0)

  # GIT CASES (12-01): the -Path base and the scanned diff text must not depend on the console code page or on EOL.
  # Temp repo, LF blob vs CRLF working file, console forced to cp437. Tokens are built from $bad /
  # $bad2 at runtime: a new literal token in this file would make a commit of it trip its own check.
  Write-Host 'GIT CASES - temp repo, LF blob vs CRLF working file, console forced to cp437:'
  $tok2 = $bad2.Split(' ')[-1]
  $tmp = Join-Path $env:TEMP ('crst_' + [System.Guid]::NewGuid().ToString('N'))
  $oldOut = [Console]::OutputEncoding
  $gitOk = $false
  try {
    New-Item -ItemType Directory -Path $tmp | Out-Null
    $f = Join-Path $tmp 't.txt'
    $u8 = New-Object System.Text.UTF8Encoding($false)
    $body = 'line one' + "`r`n" + [string][char]0x00E9 + ' ' + $bad + "`r`n" + 'line three' + "`r`n"
    [System.IO.File]::WriteAllText($f, $body, $u8)
    $prevEAP = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
    & git -C $tmp init -q 2>&1 | Out-Null
    & git -C $tmp config core.autocrlf true
    & git -C $tmp config user.name crst
    & git -C $tmp config user.email crst@invalid
    & git -C $tmp add t.txt 2>&1 | Out-Null
    & git -C $tmp commit -q -m base 2>&1 | Out-Null
    & git -C $tmp update-ref refs/remotes/origin/master HEAD
    # The blob went in LF (autocrlf=true at add). Path cases run with autocrlf=false, where --no-index does NOT
    # normalize EOL: g1 then stays 0 only because of --ignore-cr-at-eol.
    & git -C $tmp config core.autocrlf false
    $ErrorActionPreference = $prevEAP
    [Console]::OutputEncoding = [System.Text.Encoding]::GetEncoding(437)

    # NEG: an unchanged file with a pre-existing non-ASCII + token line must give 0 hits.
    $g1 = @(Scan-Text (Get-PathAddedText $tmp 't.txt' $f 'origin/master') 'g1')
    # Discriminator: the pre-12-01 base (console-decoded pipe + Set-Content) on the same file must trip, or g1 proves nothing.
    $lb = Join-Path $tmp 'legacy_base'
    $prevEAP = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
    & git -C $tmp show 'origin/master:t.txt' | Set-Content -Path $lb -Encoding utf8
    $ld = & git -C $tmp diff --no-index --unified=0 -- $lb $f 2>&1 | Where-Object { $_ -is [string] }
    $ErrorActionPreference = $prevEAP
    $gL = @(Scan-Text (($ld | Where-Object { $_ -match '^\+' -and $_ -notmatch '^\+\+\+' }) -join "`n") 'legacy')
    # + a clean line -> 0 hits.
    [System.IO.File]::AppendAllText($f, ($ok + "`r`n"), $u8)
    $g2 = @(Scan-Text (Get-PathAddedText $tmp 't.txt' $f 'origin/master') 'g2')
    # + U+2014 glued to an LL filename: only a \b pattern can see it, and only under a UTF-8 decode -> > 0 hits.
    [System.IO.File]::AppendAllText($f, ([string][char]0x2014 + $tok2 + "`r`n"), $u8)
    $g3 = @(Scan-Text (Get-PathAddedText $tmp 't.txt' $f 'origin/master') 'g3')
    # Staged mode, same two added lines -> > 0 hits; the old console-decoded read of the same diff -> 0 (discriminator).
    $prevEAP = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
    & git -C $tmp config core.autocrlf true   # stage LF, so only the two appended lines are new
    & git -C $tmp add t.txt 2>&1 | Out-Null
    $sd = & git -C $tmp diff --cached --unified=0 2>$null
    $ErrorActionPreference = $prevEAP
    $gS  = @(Scan-Text (Get-StagedAddedText $tmp) 'gS')
    $gSL = @(Scan-Text (($sd | Where-Object { $_ -match '^\+' -and $_ -notmatch '^\+\+\+' }) -join "`n") 'stagedLegacy')
    "  g1 unchanged file     hits: $($g1.Count)  (expect 0)"
    "  legacy base, same file hits: $($gL.Count)  (expect > 0: proves the console really mangles)"
    "  g2 + clean line       hits: $($g2.Count)  (expect 0)"
    "  g3 + U+2014 token     hits: $($g3.Count)  (expect > 0)"
    "  gS staged, same lines hits: $($gS.Count)  (expect > 0)"
    "  legacy staged read    hits: $($gSL.Count)  (expect 0: proves the decode case discriminates)"
    $gitOk = ($g1.Count -eq 0 -and $gL.Count -gt 0 -and $g2.Count -eq 0 -and $g3.Count -gt 0 -and $gS.Count -gt 0 -and $gSL.Count -eq 0)
  } catch {
    Write-Host ('  git cases threw: ' + $_.Exception.Message)
  } finally {
    try { [Console]::OutputEncoding = $oldOut } catch { }
    if ($tmp -like '*\crst_*' -and (Test-Path -LiteralPath $tmp)) { Remove-Item -LiteralPath $tmp -Recurse -Force -ErrorAction SilentlyContinue }
  }
  if ($memOk -and $gitOk) { Write-Host 'SELF-TEST PASS'; exit 0 }
  Write-Host 'SELF-TEST FAIL'; exit 1
}

# WHICH REPO (10-05): the COMMITTING worktree, never this script's own checkout. core.hooksPath points every
# worktree of this clone at ONE shared hook that runs one checkout's tools/cleanroom_check.ps1, and git runs a hook in the
# committing worktree's root with GIT_INDEX_FILE set to THAT worktree's index. The old `Split-Path -Parent $PSScriptRoot`
# diffed that one checkout (its HEAD, or another worktree's index against it), so a fingerprint staged in any other worktree
# was judged against the wrong tree. Resolve from the current directory; fall back to this checkout only on failure.
$prevEAP = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
$top = [string](@(& git rev-parse --show-toplevel 2>$null) | Select-Object -First 1)
$topRc = $LASTEXITCODE
$ErrorActionPreference = $prevEAP
$repo = if ($topRc -eq 0 -and $top.Trim()) { $top.Trim().Replace('/', '\') } else { Split-Path -Parent $PSScriptRoot }
$repoFrom = if ($topRc -eq 0 -and $top.Trim()) { 'cwd' } else { 'script dir (git rev-parse failed in ' + (Get-Location).Path + ')' }
# A relative GIT_INDEX_FILE is relative to the hook's cwd; `git -C $repo` must still find the same index.
if ($env:GIT_INDEX_FILE -and -not [System.IO.Path]::IsPathRooted($env:GIT_INDEX_FILE)) { $env:GIT_INDEX_FILE = Join-Path (Get-Location).Path $env:GIT_INDEX_FILE }
$where = 'repo=' + $repo + ' (from ' + $repoFrom + ')' + $(if ($env:GIT_INDEX_FILE) { ' index=' + $env:GIT_INDEX_FILE } else { '' })
# FAIL CLOSED on a message file that is not there (found 10-04: a wrong -MessageFile path returned 0 with nothing checked).
if ($MessageFile -and -not (Test-Path -LiteralPath $MessageFile)) {
  Write-Host ('cleanroom_check: -MessageFile "' + $MessageFile + '" not found - REFUSING (an unread message cannot be checked). ' + $where)
  exit 2
}
$all  = @()

if ($Path) {
  # Check only what is NEW relative to what is already published, mirroring the hook's added-lines
  # semantics. Scanning whole files would be useless in practice: the owner ruled "no scrubbing", so
  # the dossier and the exposure audit legitimately retain symbols from before the ruling, and a
  # whole-file scan would fail every future commit to them and train everyone to reflex-override.
  foreach ($f in $Path) {
    $full = (Resolve-Path $f).Path
    $rel = $full.Substring($repo.Length).TrimStart('\','/') -replace '\\','/'
    # ls-tree, not `cat-file -e`: cat-file writes to stderr when the path is absent, and in
    # PowerShell 5.1 a native command's stderr becomes a NativeCommandError that aborts the script
    # even with 2>$null. ls-tree just returns empty. (Our own tooling notes warn about this trap;
    # I walked into it anyway.)
    $exists = [bool](& git -C $repo ls-tree --name-only "origin/master" -- $rel)
    if ($exists) {
      # Byte-exact base + UTF-8 diff text + CR-at-EOL ignored: see Invoke-GitBytes / Get-PathAddedText (12-01).
      # (git's stderr is read by the helper, so the PS 5.1 NativeCommandError trap does not arise there.)
      $all += Scan-Text (Get-PathAddedText $repo $rel $full 'origin/master') "$rel (new lines vs origin/master)"
    } else {
      # UTF-8 (BOM-detected) rather than Get-Content's ANSI default, same \b reason as above.
      $all += Scan-Text ([System.IO.File]::ReadAllText($full, [System.Text.Encoding]::UTF8)) "$rel (new file)"
    }
  }
} else {
  # Added lines only, so existing files and the exposure audit do not trip it. Read as bytes, decoded UTF-8 (12-01).
  $all += Scan-Text (Get-StagedAddedText $repo) 'staged-diff(added lines)'
}

# Commit message, when the hook passes one.
$msg = ''
if ($MessageFile -and (Test-Path $MessageFile)) {
  $msg = Get-Content $MessageFile -Raw
  $all += Scan-Text $msg 'commit-message'
}

if ($all.Count -eq 0) { exit 0 }

if ($msg -match 'CLEANROOM-OK:\s*(.+)') {
  Write-Host "cleanroom_check: $($all.Count) hit(s), OVERRIDDEN - $($Matches[1].Trim()) [$where]"
  $all | ForEach-Object { Write-Host "    $($_.Where): $($_.Match)" }
  exit 0
}

Write-Host ''
Write-Host '=============================================================='
Write-Host ' CLEAN-ROOM CHECK FAILED - LL/Firestorm source material found'
Write-Host '=============================================================='
Write-Host (' checked: ' + $where)
$all | Group-Object Match | Sort-Object Count -Descending | ForEach-Object {
  Write-Host ("  {0,-34} x{1}   ({2})" -f $_.Name, $_.Count, $_.Group[0].Where)
}
Write-Host ''
Write-Host ' Owner ruling 2026-08-21: one party may modify Firestorm to build the comparison'
Write-Host ' tool; a SEPARATE party does clean-room work on opengirl. They do not exchange'
Write-Host ' implementation detail. Report OBSERVATIONS and DATA, not internals.'
Write-Host ''
Write-Host ' Rewrite in terms of what was measured, or - if this is genuinely legitimate'
Write-Host ' (an exposure audit, a policy doc) - add to the commit message:'
Write-Host '     CLEANROOM-OK: <reason>'
Write-Host ''
exit 1
