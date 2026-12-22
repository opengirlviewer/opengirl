# tools/runtime_update_test.ps1 - selftest: a new release in a clone keeps what OpenGirl saved in runtime\. PURE ASCII.
# Runs start.ps1 -NoLaunch in a scratch Suite folder with two tiny made-up releases (their zips are already in
# .suite\dl\ with the right sha256, so nothing is downloaded) and made-up settings. No viewer starts.
#   A  update            settings, chats, logins, logs, cache, window places kept; the old release's dll and shaders gone
#   B  cut short between the two renames (runtime\ missing, runtime.old\ whole)   the next start loses nothing
#   C  cut short after the swap (runtime.old\ still holds logs\)                  the next start brings them over
#   D  a file of runtime\ is open (OpenGirl runs)                                 the update stops, runtime\ is untouched
#   E  runtime.old\ holds the person's files and runtime\ is a fresh release      the next start copies them before it deletes
#   F  two starts at the same moment                                              nothing is lost, both end
#   G  runtime.new\ is held by another program at the second rename                the old runtime\ is back, then an update works
#   H  cut short between the renames, and runtime.old\ is in use at the next start   no new release goes in without the files
#   MECH  the same update with the copy step taken out of start.ps1 must LOSE the settings (proves case A sees that step)
# EXIT: 0 every case as expected; 1 otherwise.
# -Start: test another start.ps1 (the one of v0.7.3.1 fails case A).
param([string]$Start = '')
$ErrorActionPreference = 'Stop'
if (-not $Start) { $Start = Join-Path (Split-Path -Parent $PSScriptRoot) 'start.ps1' }
$tag = 'opensuite_runtime_test_' + [Guid]::NewGuid().ToString('N').Substring(0, 8)
$scratch = Join-Path ([IO.Path]::GetTempPath()) $tag
$script:fail = 0
function Check([string]$name, [bool]$ok) { if (-not $ok) { $script:fail++ }; Write-Output ('{0} {1}' -f $(if ($ok) { 'ok  ' } else { 'FAIL' }), $name) }
function Put([string]$p, [string]$t) { New-Item -ItemType Directory -Force -Path (Split-Path -Parent $p) | Out-Null; [IO.File]::WriteAllText($p, $t) }
function Text([string]$p) { if (Test-Path -LiteralPath $p -PathType Leaf) { [IO.File]::ReadAllText($p) } else { '(none)' } }
function New-Release([string]$sr, [string]$ver, [hashtable]$files) {
  $b = Join-Path $scratch ('build_' + $ver); foreach ($k in $files.Keys) { Put (Join-Path $b $k) $files[$k] }
  foreach ($e in 'cache', 'hudcache', 'logs') { New-Item -ItemType Directory -Force -Path (Join-Path $b $e) | Out-Null }
  $z = Join-Path $sr ('.suite\dl\rt-' + $ver + '.zip'); New-Item -ItemType Directory -Force -Path (Split-Path -Parent $z) | Out-Null
  Compress-Archive -Path (Join-Path $b '*') -DestinationPath $z -Force; Remove-Item -Recurse -Force -LiteralPath $b
  return (Get-FileHash -Algorithm SHA256 -LiteralPath $z).Hash.ToLowerInvariant()
}
function Set-Lock([string]$sr, [string]$ver, [string]$sha) {
  Put (Join-Path $sr 'opengirl.lock') ('{"repo":"none","tag":"' + $ver + '","sha":"sha-of-' + $ver + '","release_base":"http://127.0.0.1:9","assets":{"rt-' + $ver + '.zip":"' + $sha + '"},"features":{}}')
}
$kitOld = @{ 'opengirl.exe' = 'exe old'; 'gone.dll' = 'dll old'; 'shaders\gone.spv' = 'old'; 'assets\a.png' = 'art old'; 'imgui.ini' = 'kit places'; 'ellie-providers.json' = 'kit'; 'config\panel_layout_1.ini' = 'old' }
$kitNew = @{ 'opengirl.exe' = 'exe new'; 'new.dll' = 'dll new'; 'shaders\new.spv' = 'new'; 'assets\a.png' = 'art new'; 'imgui.ini' = 'kit places 2'; 'ellie-providers.json' = 'kit 2' }
$mine = @('preferences.txt', 'chat_history.txt', 'im_history.txt', 'friend_notes.txt', 'login_profiles\creds.txt', 'imgui.ini', 'ellie-providers.json', 'logs\chat_1.log', 'cache\tex.bin')
# A Suite folder on the old release with made-up files in runtime\; the lock already names the new release.
function New-Suite([string]$name, [string]$startText) {
  $sr = Join-Path $scratch $name
  Put (Join-Path $sr 'start.ps1') $startText
  Put (Join-Path $sr 'tools\find_claude.ps1') 'function Resolve-Claude { return $null }'
  Put (Join-Path $sr 'opengirl\opengirlH.cabal') 'stand-in'
  Put (Join-Path $sr '.venv\Scripts\python.exe') 'stand-in'
  Set-Lock $sr 'v1' (New-Release $sr 'v1' $kitOld); [void](Invoke-Start $sr)
  foreach ($m in $mine) { Put (Join-Path $sr ('runtime\' + $m)) ('mine ' + $m) }
  Set-Lock $sr 'v2' (New-Release $sr 'v2' $kitNew)
  return $sr
}
function Invoke-Start([string]$sr) {
  $ea = $ErrorActionPreference; $ErrorActionPreference = 'Continue'
  try { return ((& powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Join-Path $sr 'start.ps1') -NoLaunch 2>&1 | Out-String)) } finally { $ErrorActionPreference = $ea }
}
function Get-Lost([string]$sr) { return @($mine | Where-Object { (Text (Join-Path $sr ('runtime\' + $_))) -ne ('mine ' + $_) }) }
function Check-Updated([string]$c, [string]$sr) {
  $lost = @(Get-Lost $sr)
  Check ($c + ' every made-up file is still there' + $(if ($lost.Count) { ' (lost: ' + ($lost -join ', ') + ')' } else { '' })) ($lost.Count -eq 0)
  Check ($c + ' the new release is in place') ((Text (Join-Path $sr 'runtime\opengirl.exe')) -eq 'exe new' -and (Text (Join-Path $sr 'runtime\assets\a.png')) -eq 'art new' -and (Text (Join-Path $sr 'runtime\.pinned_sha')).Trim() -eq 'sha-of-v2')
  Check ($c + ' no dll, shader or panel layout of the old release is left') (-not ((Test-Path (Join-Path $sr 'runtime\gone.dll')) -or (Test-Path (Join-Path $sr 'runtime\shaders\gone.spv')) -or (Test-Path (Join-Path $sr 'runtime\config\panel_layout_1.ini'))))
  Check ($c + ' runtime.old\ and runtime.new\ are gone') (-not ((Test-Path (Join-Path $sr 'runtime.old')) -or (Test-Path (Join-Path $sr 'runtime.new'))))
}
try {
  $src = [IO.File]::ReadAllText($Start)
  $a = New-Suite 'a' $src; $out = Invoke-Start $a; Check-Updated 'A' $a

  $b = New-Suite 'b' $src; Rename-Item -LiteralPath (Join-Path $b 'runtime') -NewName 'runtime.old'
  $out = Invoke-Start $b; Check-Updated 'B' $b

  $c = New-Suite 'c' $src; [void](Invoke-Start $c)
  Put (Join-Path $c 'runtime.old\logs\chat_0.log') 'mine too'; Put (Join-Path $c 'runtime.old\cache\tex2.bin') 'mine too'
  $out = Invoke-Start $c; Check-Updated 'C' $c
  Check 'C the files left in runtime.old\ came over' ((Text (Join-Path $c 'runtime\logs\chat_0.log')) -eq 'mine too' -and (Text (Join-Path $c 'runtime\cache\tex2.bin')) -eq 'mine too')

  $d = New-Suite 'd' $src
  $hold = [IO.File]::Open((Join-Path $d 'runtime\opengirl.exe'), 'Open', 'Read', 'Read')
  try { $out = Invoke-Start $d } finally { $hold.Close() }
  Check 'D the update says why it stopped' ($out -match 'could not be replaced')
  Check 'D runtime\ is the old release, with every made-up file' ((Text (Join-Path $d 'runtime\opengirl.exe')) -eq 'exe old' -and (Text (Join-Path $d 'runtime\gone.dll')) -eq 'dll old' -and @(Get-Lost $d).Count -eq 0)
  $out = Invoke-Start $d; Check-Updated 'D then, with OpenGirl closed:' $d

  $e = New-Suite 'e' $src; [void](Invoke-Start $e)
  New-Item -ItemType Directory -Force -Path (Join-Path $e 'runtime.old') | Out-Null
  foreach ($m in $mine | Where-Object { $_ -notmatch '^(imgui|ellie)' }) { $o = Join-Path $e ('runtime.old\' + $m); New-Item -ItemType Directory -Force -Path (Split-Path -Parent $o) | Out-Null; Move-Item -LiteralPath (Join-Path $e ('runtime\' + $m)) -Destination $o }
  $out = Invoke-Start $e; Check-Updated 'E' $e

  $f = New-Suite 'f' $src; $ps = @()
  foreach ($k in 1, 2) { $ps += Start-Process powershell.exe -ArgumentList ('-NoProfile -ExecutionPolicy Bypass -File "' + (Join-Path $f 'start.ps1') + '" -NoLaunch') -PassThru -WindowStyle Hidden }
  Check 'F both starts ended' (@($ps | Where-Object { $_.WaitForExit(90000) }).Count -eq 2); Check-Updated 'F' $f

  $line2 = '  try { Rename-Folder $new ''runtime'' } catch {'
  if (-not $src.Contains($line2)) { Check 'G the second rename is in start.ps1' $false }
  else {
    $g = New-Suite 'g' $src   # the hold is put in after the old release is there
    Put (Join-Path $g 'start.ps1') $src.Replace($line2, "  `$h = [IO.File]::Open((Join-Path `$new 'opengirl.exe'), 'Open', 'Read', 'Read')`n" + $line2)
    $out = Invoke-Start $g
    Check 'G it says so, and the old release is back with every made-up file' ($out -match 'could not be put in place' -and (Text (Join-Path $g 'runtime\opengirl.exe')) -eq 'exe old' -and @(Get-Lost $g).Count -eq 0)
    Put (Join-Path $g 'start.ps1') $src; $out = Invoke-Start $g; Check-Updated 'G then:' $g
  }

  $h = New-Suite 'h' $src; Rename-Item -LiteralPath (Join-Path $h 'runtime') -NewName 'runtime.old'
  $hold = [IO.File]::Open((Join-Path $h 'runtime.old\imgui.ini'), 'Open', 'Read', 'ReadWrite')
  try { $out = Invoke-Start $h } finally { $hold.Close() }
  Check 'H the start stops, and runtime.old\ is whole' (-not (Test-Path (Join-Path $h 'runtime')) -and (Text (Join-Path $h 'runtime.old\imgui.ini')) -eq 'mine imgui.ini')
  $out = Invoke-Start $h; Check-Updated 'H then:' $h

  $line = '$kept = Copy-PersonFiles $runtime $new'
  if (-not $src.Contains($line)) { Check 'MECH the copy line is in start.ps1' $false }
  else {
    $m = New-Suite 'm' $src.Replace($line, '$kept = 0').Replace('$null = Copy-PersonFiles $old $runtime -OnlyMissing', ''); [void](Invoke-Start $m)
    Check 'MECH without the copy step the settings are lost' (@(Get-Lost $m) -contains 'preferences.txt')
  }
} finally { if ((Split-Path -Leaf $scratch) -like 'opensuite_runtime_test_*' -and (Test-Path -LiteralPath $scratch)) { Remove-Item -Recurse -Force -LiteralPath $scratch } }
if ($script:fail) { Write-Output ('FAIL (' + $script:fail + ')'); exit 1 }
Write-Output 'PASS'; exit 0
