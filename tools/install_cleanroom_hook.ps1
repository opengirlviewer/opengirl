# install_cleanroom_hook.ps1 - wire cleanroom_check.ps1 into this clone's commit-msg hook.
#
# ⚠ GIT HOOKS ARE PER-CLONE. Git does not distribute them. Running this on one machine protects
# that machine only - every clone needs it run separately, and a fresh clone has none.
# A guard installed in one clone says nothing about any other clone. Do not describe this as
# enforcement anywhere it has not been installed and proven to run.
#
# Uses commit-msg rather than pre-commit because that hook receives the message file, so one hook
# covers BOTH the staged diff and the commit message. It refuses to clobber an existing hook.
#
#   powershell -File tools/install_cleanroom_hook.ps1           # from the clone root
#   powershell -File tools/install_cleanroom_hook.ps1 -Force    # replace existing

param([switch]$Force)

$ErrorActionPreference = 'Stop'
$repo = Split-Path -Parent $PSScriptRoot

# ⚠ RESPECT core.hooksPath. Getting this wrong is not theoretical: the first version of this script
# installed into .git/hooks, the drill commit sailed straight through, and the reason was that this
# clone sets core.hooksPath=.githooks - so git never looks at .git/hooks at all. The hook existed,
# was correct, and was never run. Exactly the failure this whole exercise is about.
#
# Worse: on 2026-08-21 that configured directory DID NOT EXIST, meaning every hook in this clone
# was silently disabled. A hooksPath pointing nowhere disables hooks without any error.
$configured = (& git -C $repo config --get core.hooksPath)
if ($configured) {
  $hookDir = $configured.Trim()
  if (-not [System.IO.Path]::IsPathRooted($hookDir)) { $hookDir = Join-Path $repo $hookDir }
  Write-Host "core.hooksPath is set: $hookDir"
  if (-not (Test-Path $hookDir)) {
    Write-Host '  ...and it DID NOT EXIST - every hook in this clone was silently disabled. Creating it.'
  }
} else {
  $gitDir = (& git -C $repo rev-parse --git-common-dir).Trim()
  if (-not [System.IO.Path]::IsPathRooted($gitDir)) { $gitDir = Join-Path $repo $gitDir }
  $hookDir = Join-Path $gitDir 'hooks'
}
if (-not (Test-Path $hookDir)) { New-Item -ItemType Directory -Path $hookDir -Force | Out-Null }
$hook = Join-Path $hookDir 'commit-msg'

if ((Test-Path $hook) -and -not $Force) {
  Write-Host "REFUSING: $hook already exists. Inspect it and merge by hand, or pass -Force."
  Write-Host 'Silently replacing another guard would be worse than not installing this one.'
  exit 1
}

# The body is the TRACKED .githooks/commit-msg (2026-11-26). It runs the COMMITTING
# worktree's own tools/cleanroom_check.ps1 and refuses when that worktree has none. The old body here ran ONE fixed
# absolute path to a single checkout's tools/cleanroom_check.ps1 in every clone: a checker fix reached a clone only when
# that checkout's working tree moved, and a machine without that checkout got a hook that errored.
$tracked = Join-Path $repo '.githooks\commit-msg'
if (-not (Test-Path -LiteralPath $tracked)) { Write-Host "REFUSING: no tracked hook at $tracked (this checkout predates it)."; exit 1 }
if ((Resolve-Path -LiteralPath $hookDir).Path.TrimEnd('\') -ieq (Resolve-Path -LiteralPath (Join-Path $repo '.githooks')).Path.TrimEnd('\')) {
  Write-Host "core.hooksPath IS this checkout's .githooks: the tracked hook is used as is (nothing copied)."
} else {
  # Byte copy: the hook must stay LF (sh), whatever this checkout's autocrlf did to the tracked file.
  $bytes = [IO.File]::ReadAllBytes($tracked)
  $text = [Text.Encoding]::ASCII.GetString($bytes).Replace("`r`n", "`n")
  [IO.File]::WriteAllBytes($hook, [Text.Encoding]::ASCII.GetBytes($text))
}
Write-Host "installed: $hook"
Write-Host 'Now PROVE it fires before believing it. This project has been burned by a gate that'
Write-Host 'was documented as enforced for months while no such hook existed.'
