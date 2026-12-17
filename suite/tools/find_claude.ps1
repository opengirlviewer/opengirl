# tools/find_claude.ps1 - dot-source it, then call Resolve-Claude. PURE ASCII.
# Returns the full path of claude (Claude Code), or '' when it is not installed.
# Why: the Suite (and every script it starts, the docked terminal included) keeps the PATH it was started with. Right
# after Claude Code is installed from the Suite, that PATH is stale: claude is installed but "not on PATH" until the
# Suite is restarted. So, in order:
#   1. claude on this process's PATH;
#   2. the Machine + User PATH read again from the registry (what a new window would get); on a hit this process's
#      PATH is replaced with it, so children find claude too;
#   3. the official installer's own folder, %USERPROFILE%\.local\bin\claude.exe; on a hit that folder is put first on
#      this process's PATH.
# Nothing is written outside this process.
function Resolve-Claude {
  $c = Get-Command claude -ErrorAction SilentlyContinue | Select-Object -First 1
  if ($c) { return [string]$c.Source }
  $fresh = @([Environment]::GetEnvironmentVariable('Path', 'Machine'), [Environment]::GetEnvironmentVariable('Path', 'User')) |
    Where-Object { $_ }
  if ($fresh) {
    $old = $env:PATH
    $env:PATH = ($fresh -join ';')
    $c = Get-Command claude -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($c) { return [string]$c.Source }
    $env:PATH = $old
  }
  if ($env:USERPROFILE) {
    $bin = Join-Path $env:USERPROFILE '.local\bin'
    $exe = Join-Path $bin 'claude.exe'
    if (Test-Path -LiteralPath $exe -PathType Leaf) {
      $env:PATH = $bin + ';' + $env:PATH
      return [string]$exe
    }
  }
  return ''
}
