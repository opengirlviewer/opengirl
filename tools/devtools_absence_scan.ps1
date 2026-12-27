# tools/devtools_absence_scan.ps1 - prove a USER kit carries none of the developer capture tools (lane-DEVTOOLS, 2026-11-12).
#
# WHY: owner ruling 2026-11-10: the capture / UUID tools leave user builds as a COMPILE-TIME dev-only build (cabal flag
# dev-tools, engine CMake option BG_DEV_TOOLS). "We compiled it out" is a claim; this script checks the bytes of what ships.
#
# WHAT: byte search (ASCII and UTF-16LE) of every .exe and .dll under <Dir> (opengirl.exe, the worker exes, sl-engine-dll.dll,
# anything else in the kit) for marker strings that only the dev-tool code carries.
#   CAP markers  - string literals inside the capture WRITER (cabal flag capture or dev-tools -> CPP BG_CAPTURE): the
#                  capture-only (OpenSuite record) flavor and the dev flavor carry them, a user kit never does.
#   DEV markers  - string literals inside the dev-only code (file suffixes, env names, log tags, the canary BG_DEVTOOLS_BUILD).
#   GONE markers - the throwaway diagnostics that were DELETED outright (no flavor may carry them).
#   REC markers  - the record build's own identity (Yeuph ruling 2026-12-20): the login channel OpenGirlDev, compiled ONLY under
#                  BG_CAPTURE without BG_DEV_TOOLS (app/OpenGirl.hs [REC-CHANNEL]). The capture-only kit MUST carry it; a user
#                  kit and a dev kit never do (both sign in as OpenGirl). So a record exe that says OpenGirl, or a user exe
#                  that says OpenGirlDev, fails its pin. Scanned as 'penGirlDev' (GHC peels the first char; see the marker).
#   NOT markers  - OPENGIRL_NETCAPTURE_PATH (old name BABYGIRL_NETCAPTURE_PATH) and NRPCAP: the replay READER uses both and stays in user builds on purpose.
#                  OPENGIRL_SCOUT too: the automation-launch classifier (LaunchDisposition) reads it in every flavor, so the
#                  Scout row uses a knob name only the dev block carries. RadiusProbe has NO row: its only dev-guarded
#                  literal (the arm env) is a prefix of its knob / log literals, which every flavor compiles (2026-12-13).
#
# MODES:
#   default     user-kit check: every CAP, DEV, GONE and REC marker must be ABSENT. Exit 1 on any hit.
#   -Capture    capture-only kit (2026-12-13): every CAP and REC marker PRESENT, every DEV and GONE marker ABSENT.
#   -ExpectAll  dev-kit POSITIVE CONTROL: every CAP and DEV marker must be PRESENT (in some binary), every GONE and REC marker absent.
#               Required next to every user scan: a scan that finds nothing in both kits proves nothing.
#   -HaskellOnly  only the Haskell-side markers (use while the engine stage is not built yet; the packet must say so).
#   -Capture and -ExpectAll together = usage error (exit 2).
#
# RELEASE STAMP (default and -Capture modes, not -ExpectAll; TPV-FIX, Envy ruling 2026-12-07: a release kit never ships n = 0): every viewer exe
#   must carry ONE "BG_RELEASE_STAMP n=<count> git=full" literal (app/BuildStamp.hs; the 4th part of 0.5.0.<n>) with
#   n >= 1. n=0, git=shallow / none, two different stamps, or no stamp in an exe that has the "[RELEASE] " code = REFUSE,
#   exit 1, FAIL verdict (make_friend_kit and make_friend_setup stop on it). No stamp AND no "[RELEASE] " code = an exe
#   built before the stamp: n/a, not judged (remote_build.ps1 runs master's copy of this scan on user pins of older shas).
#
# OUTBOUND MODES ([OUTBOUND], owner ruling 2026-12-13: a build from the public source never contacts a server we run):
#   -Source <exe or dir> -Endpoints <json>    every endpoint VALUE in the release endpoints file must be ABSENT.
#   -Official <exe or dir> -Endpoints <json>  every endpoint VALUE must be PRESENT (the release build did not lose them).
#   Run both on the two exes of ONE tag (default flags vs -f official), so the scan provably discriminates. The values
#   are never printed, not even in an error: output names keys and counts only. Keys (the generator's schema,
#   tools/release_endpoints_gen.ps1): update_manifest_url, crash_upload_url, crash_upload_key; an unknown key = REFUSE.
#
# Usage:  powershell -NoProfile -File tools/devtools_absence_scan.ps1 -Dir <kit dir> [-Capture | -ExpectAll] [-HaskellOnly]
#         powershell -NoProfile -File tools/devtools_absence_scan.ps1 -Source|-Official <exe or dir> -Endpoints <json>
# Exit:   0 PASS, 1 FAIL, 2 usage (no dir / no binaries / -Capture with -ExpectAll / bad endpoints file).
# PURE ASCII ONLY (PS 5.1).
param(
  [string]$Dir,
  [switch]$Capture,
  [switch]$ExpectAll,
  [switch]$HaskellOnly,
  [string]$Source,
  [string]$Official,
  [string]$Endpoints
)
$ErrorActionPreference = 'Stop'
if ($Capture -and $ExpectAll) { Write-Output 'USAGE: -Capture and -ExpectAll are different kits; pass one'; exit 2 }

if ($Source -or $Official) {
  if ($Source -and $Official) { Write-Output 'USAGE: -Source and -Official are two runs, never one'; exit 2 }
  if ($Dir -or $Capture -or $ExpectAll -or $HaskellOnly) { Write-Output 'USAGE: -Source / -Official take no -Dir / -Capture / -ExpectAll / -HaskellOnly'; exit 2 }
  if (-not $Endpoints) { Write-Output 'USAGE: -Endpoints <release endpoints json> is required'; exit 2 }
  if (-not (Test-Path -LiteralPath $Endpoints -PathType Leaf)) { Write-Output 'USAGE: the -Endpoints file does not exist'; exit 2 }
  $obMode = $(if ($Source) { 'source' } else { 'official' })
  $obTarget = $(if ($Source) { $Source } else { $Official })
  if (-not (Test-Path -LiteralPath $obTarget)) { Write-Output ('USAGE: no such exe / dir: ' + $obTarget); exit 2 }
  if (Test-Path -LiteralPath $obTarget -PathType Container) {
    $obBins = @(Get-ChildItem -LiteralPath $obTarget -Recurse -File -EA SilentlyContinue | Where-Object { $_.Extension -in @('.exe', '.dll') } | Sort-Object FullName)
  } else {
    $obBins = @(Get-Item -LiteralPath $obTarget)
  }
  if ($obBins.Count -eq 0) { Write-Output ('USAGE: no .exe / .dll under ' + $obTarget); exit 2 }
  # The values are read, never printed: a JSON parse error can quote the file, so its message is not shown either.
  $obJson = $null
  try { $obJson = [IO.File]::ReadAllText($Endpoints) | ConvertFrom-Json } catch { $obJson = $null }
  if ($null -eq $obJson) { Write-Output '[OUTBOUND-SCAN] REFUSE: the endpoints file is not a JSON object (content not shown)'; exit 2 }
  $obSchema = @('update_manifest_url', 'crash_upload_url', 'crash_upload_key')
  $obProps = @($obJson.PSObject.Properties)
  $obUnknown = @($obProps | Where-Object { $obSchema -cnotcontains $_.Name } | ForEach-Object { $_.Name })
  if ($obUnknown.Count) { Write-Output ('[OUTBOUND-SCAN] REFUSE: unknown key(s) ' + ($obUnknown -join ',') + '; schema: ' + ($obSchema -join ',')); exit 2 }
  $obNonText = @($obProps | Where-Object { ($null -ne $_.Value) -and -not ($_.Value -is [string]) } | ForEach-Object { $_.Name })
  if ($obNonText.Count) { Write-Output ('[OUTBOUND-SCAN] REFUSE: not a string: ' + ($obNonText -join ',')); exit 2 }
  $obWant = @($obProps | Where-Object { ($_.Value -is [string]) -and ($_.Value.Length -gt 0) })
  if ($obWant.Count -eq 0) { Write-Output '[OUTBOUND-SCAN] REFUSE: no non-empty endpoint value to look for (a scan for nothing proves nothing)'; exit 2 }
  $obShort = @($obWant | Where-Object { $_.Value.Length -lt 12 } | ForEach-Object { $_.Name })
  if ($obShort.Count) { Write-Output ('[OUTBOUND-SCAN] REFUSE: value under 12 chars (too weak to search): ' + ($obShort -join ',')); exit 2 }
  $obLatin = [Text.Encoding]::GetEncoding(28591)
  $obCount = @{}; foreach ($obP in $obWant) { $obCount[$obP.Name] = 0 }
  foreach ($obBin in $obBins) {
    $obHay = $obLatin.GetString([IO.File]::ReadAllBytes($obBin.FullName))
    foreach ($obP in $obWant) {
      foreach ($obForm in @([Text.Encoding]::ASCII.GetBytes($obP.Value), [Text.Encoding]::Unicode.GetBytes($obP.Value))) {
        $obNeedle = $obLatin.GetString($obForm)
        $obAt = $obHay.IndexOf($obNeedle, [StringComparison]::Ordinal)
        while ($obAt -ge 0) { $obCount[$obP.Name]++; $obAt = $obHay.IndexOf($obNeedle, $obAt + 1, [StringComparison]::Ordinal) }
      }
    }
  }
  $obReport = @($obWant | ForEach-Object { $_.Name + '=' + $obCount[$_.Name] }) -join ' '
  $obIn = 'in ' + $obBins.Count + ' binaries'
  if ($obMode -eq 'source') {
    $obBad = @($obWant | Where-Object { $obCount[$_.Name] -gt 0 } | ForEach-Object { $_.Name })
    if ($obBad.Count) { Write-Output ('[OUTBOUND-SCAN] FAIL source: endpoint value(s) PRESENT ' + $obIn + ': ' + $obReport); exit 1 }
    Write-Output ('[OUTBOUND-SCAN] PASS source: 0 of ' + $obWant.Count + ' endpoint values ' + $obIn + ' (' + $obReport + ')'); exit 0
  } else {
    $obBad = @($obWant | Where-Object { $obCount[$_.Name] -eq 0 } | ForEach-Object { $_.Name })
    if ($obBad.Count) { Write-Output ('[OUTBOUND-SCAN] FAIL official: endpoint value(s) MISSING ' + $obIn + ': ' + $obReport); exit 1 }
    Write-Output ('[OUTBOUND-SCAN] PASS official: ' + $obWant.Count + ' of ' + $obWant.Count + ' endpoint values present ' + $obIn + ' (' + $obReport + ')'); exit 0
  }
}
if (-not $Dir) { Write-Output 'USAGE: -Dir <kit dir> (or -Source / -Official <exe> -Endpoints <json>)'; exit 2 }

# Each marker: the literal, its class, which side of the tree compiles it, and where it lives (for the reader of a FAIL).
$Markers = @(
  @{ M = '.meshfetch.jsonl';             C = 'CAP';  S = 'hs';     W = 'NetworkCapture writer' },
  @{ M = '.rendermaterials.jsonl';       C = 'CAP';  S = 'hs';     W = 'NetworkCapture writer' },
  @{ M = 'NRPIDX';                       C = 'CAP';  S = 'hs';     W = 'NetworkCapture index magic' },
  @{ M = '[NetCap] seal: bodies_sealed='; C = 'CAP'; S = 'hs';    W = 'NetworkCapture seal writer close line (SEAL r2)' },
  @{ M = 'OPENGIRL_SCOUT_SWEEP_MS';      C = 'DEV';  S = 'hs';     W = 'Scout knob env (Scout.hs dev block)' },
  @{ M = 'OPENGIRL_UPDATE_TEST_SIGNER';  C = 'DEV';  S = 'hs';     W = 'BetaUpdate dev knob (test signer)' },
  @{ M = 'OPENGIRL_UPDATE_MANIFEST_URL'; C = 'DEV';  S = 'hs';     W = 'BetaUpdate dev knob (manifest URL)' },
  @{ M = 'annotation_v1';                C = 'DEV';  S = 'hs';     W = 'AnnotationTool / AnnotationOracle schema' },
  @{ M = '[Annotate]';                   C = 'DEV';  S = 'hs';     W = 'AnnotationTool / ObjectPicking log tag' },
  @{ M = 'OPENGIRL_ANNOTATIONS_PATH';    C = 'DEV';  S = 'hs';     W = 'AnnotationTool output path env' },
  @{ M = 'OPENGIRL_AUTOVACUUM';          C = 'DEV';  S = 'hs';     W = 'AssetVacuum recording-end switch' },
  @{ M = 'OPENGIRL_LIVE_SCRIPT';         C = 'DEV';  S = 'hs';     W = 'LiveScript step file env' },
  @{ M = '[ORACLE-V2]';                  C = 'DEV';  S = 'hs';     W = 'Oracle scene dump / Ctrl+Shift+O chord' },
  @{ M = '{"type":"header"';             C = 'DEV';  S = 'hs';     W = 'Oracle scene dump header record' },
  @{ M = 'OPENGIRL_GEOMETRY_ORACLE_DIR'; C = 'DEV';  S = 'hs';     W = 'GeometryOracle / MarkerSchedule / MeshCache' },
  @{ M = 'BG_DEVTOOLS_BUILD';            C = 'DEV';  S = 'hs';     W = 'BuildStamp.buildFlavor canary (exe)' },
  @{ M = 'OPENGIRL_UPDATE_TEST';         C = 'DEV';  S = 'hs';     W = 'BetaUpdate test knobs (dev flavor arms the beta updater)' },
  @{ M = 'OPENGIRL_TEXDUMP_OUT';         C = 'DEV';  S = 'engine'; W = 'B1 draw_builder texture dump' },
  @{ M = 'OPENGIRL_OBJECT_ID_CAPTURE_DIR'; C = 'DEV'; S = 'engine'; W = 'B2 vk_engine object-id capture' },
  @{ M = '_object_id_capture';           C = 'DEV';  S = 'engine'; W = 'B2 vk_engine object-id capture dir' },
  @{ M = 'OPENGIRL_RDCAPTURE_';          C = 'DEV';  S = 'engine'; W = 'B3 vk_engine RenderDoc trigger' },
  @{ M = 'OPENGIRL_CAPTURE_AT_FRAME';    C = 'DEV';  S = 'engine'; W = 'B4 vk_engine G-buffer readback' },
  @{ M = 'OPENGIRL_PALDUMP_OUT';         C = 'DEV';  S = 'engine'; W = 'B5 scene_graph palette dump' },
  @{ M = 'OPENGIRL_ANIMDUMP_OUT';        C = 'DEV';  S = 'engine'; W = 'B5 renderer_api joint dump' },
  @{ M = 'OPENGIRL_STATIC_CERTV_OUT';    C = 'DEV';  S = 'engine'; W = 'B7 draw_builder certificate rows' },
  @{ M = 'OPENGIRL_BLINK_DIR';           C = 'DEV';  S = 'engine'; W = 'B7 blink_catcher frames' },
  @{ M = 'OPENGIRL_HDR_CAPTURE';         C = 'DEV';  S = 'engine'; W = 'B7 post_processing HDR dump' },
  @{ M = 'OPENGIRL_TERMDUMP_PLANT';      C = 'DEV';  S = 'engine'; W = 'TERMDUMP plant (renderer_api Renderer_Init)' },
  @{ M = 'BG_DEVTOOLS_ENGINE';           C = 'DEV';  S = 'engine'; W = 'engine flavor canary (DLL)' },
  @{ M = 'G-buffer capture complete';    C = 'DEV';  S = 'engine'; W = 'C4 vk_engine captureGBuffer (Shift+F9, WM_APP+0x6B9)' },
  @{ M = '[DebugObj]';                   C = 'GONE'; S = 'hs';     W = 'A5 deleted (Babygirl.hs)' },
  @{ M = 'OPENGIRL_DEBUG_MESH_UUID';     C = 'GONE'; S = 'hs';     W = 'A5 deleted (Babygirl.hs)' },
  @{ M = '[TEWire]';                     C = 'GONE'; S = 'hs';     W = 'A7 deleted (TextureEntry)' },
  @{ M = 'OPENGIRL_TE_WIRE_DUMP';        C = 'GONE'; S = 'hs';     W = 'A7 deleted (TextureEntry)' },
  @{ M = '[MeshUV]';                     C = 'GONE'; S = 'hs';     W = 'A7 deleted (MeshCache)' },
  @{ M = 'OPENGIRL_MESH_UV_DUMP';        C = 'GONE'; S = 'both';   W = 'A7 / B6 deleted (MeshCache, mesh_decode)' },
  # REC marker is 'penGirlDev', NOT 'OpenGirlDev': GHC -O2 peels the first Char off a string literal stored in a strict
  # String field (LoginCredentials.lcChannel is !String, src/Viewer/Login.hs:92), so the exe holds 'O' : "penGirlDev" and never the whole word (the
  # login URL beside it is stored as "ttps://login.agni..." the same way). Witness: capture pin 624f16f3 (12-20) has
  # "penGirlDev" and zero "OpenGirlDev". 'penGirlDev' matches both the peeled and the unpeeled form.
  @{ M = 'penGirlDev';                   C = 'REC';  S = 'hs';     W = 'record-build login channel OpenGirlDev, first char peeled by GHC (OpenGirl.hs [REC-CHANNEL], capture flavor only)' }
)
if ($HaskellOnly) { $Markers = @($Markers | Where-Object { $_.S -ne 'engine' }) }

if (-not (Test-Path -LiteralPath $Dir -PathType Container)) { Write-Output ('USAGE: no such dir: ' + $Dir); exit 2 }
# (Where-Object, not -Include: PS 5.1 ignores -Include under -LiteralPath and returns every file.)
$bins = @(Get-ChildItem -LiteralPath $Dir -Recurse -File -EA SilentlyContinue | Where-Object { $_.Extension -in @('.exe', '.dll') } | Sort-Object FullName)
if ($bins.Count -eq 0) { Write-Output ('USAGE: no .exe / .dll under ' + $Dir); exit 2 }
# The viewer exe: opengirl.exe (2026-12-16 name scrub on); babygirl.exe in every kit / pin built before it.
$viewerExes = @('opengirl.exe', 'babygirl.exe')
if (-not ($bins | Where-Object { $viewerExes -contains $_.Name })) { Write-Output ('USAGE: no opengirl.exe / babygirl.exe under ' + $Dir + ' (not a kit / pin dir?)'); exit 2 }

# Latin-1 maps every byte to one char 1:1, so an ordinal IndexOf over it is an exact byte search; the UTF-16LE form of a
# marker is searched the same way through its own bytes.
$latin1 = [Text.Encoding]::GetEncoding(28591)
# OLD NAME (2026-12-16 scrub): the env names were BABYGIRL_* before it, and the new code still reads them as a fallback.
# Every OPENGIRL_* marker is therefore searched under BOTH prefixes and judged as one marker: absent means absent
# under both, present (-ExpectAll) means present under at least one. Hit suffix a2 / w2 = found under the old prefix.
$currentPrefix = 'OPENGIRL_'; $legacyPrefix = 'BABYGIRL_'
$needles = foreach ($mk in $Markers) {
  @{ Mk = $mk; Enc = 'a'; S = $latin1.GetString([Text.Encoding]::ASCII.GetBytes($mk.M)) }
  @{ Mk = $mk; Enc = 'w'; S = $latin1.GetString([Text.Encoding]::Unicode.GetBytes($mk.M)) }
  if ($mk.M.StartsWith($currentPrefix, [StringComparison]::Ordinal)) {
    $oldMk = $legacyPrefix + $mk.M.Substring($currentPrefix.Length)
    @{ Mk = $mk; Enc = 'a2'; S = $latin1.GetString([Text.Encoding]::ASCII.GetBytes($oldMk)) }
    @{ Mk = $mk; Enc = 'w2'; S = $latin1.GetString([Text.Encoding]::Unicode.GetBytes($oldMk)) }
  }
}
$hits = @{}; foreach ($mk in $Markers) { $hits[$mk.M] = New-Object System.Collections.Generic.List[string] }
$binLines = New-Object System.Collections.Generic.List[string]
$stampRx = [regex]'BG_RELEASE_STAMP n=(\d{1,9}) git=([a-z]{1,16})'
$stampSeen = @()   # one entry per viewer exe: Rel, Stamps (distinct "n=.. git=.." values), HasRelease ("[RELEASE] " code present)
foreach ($b in $bins) {
  $bytes = [IO.File]::ReadAllBytes($b.FullName)
  $sha8 = ([BitConverter]::ToString((New-Object Security.Cryptography.SHA256Managed).ComputeHash($bytes))).Replace('-', '').Substring(0, 8)
  $rel = $b.FullName.Substring((Resolve-Path -LiteralPath $Dir).Path.TrimEnd('\').Length + 1)
  $binLines.Add(('  {0,-44} {1,12:N0} B  sha256 {2}' -f $rel, $b.Length, $sha8))
  $text = $latin1.GetString($bytes); $bytes = $null
  foreach ($n in $needles) {
    if ($text.IndexOf($n.S, [StringComparison]::Ordinal) -ge 0) { $hits[$n.Mk.M].Add($rel + ':' + $n.Enc) }
  }
  if ($viewerExes -contains $b.Name) {
    $vals = @($stampRx.Matches($text) | ForEach-Object { 'n=' + $_.Groups[1].Value + ' git=' + $_.Groups[2].Value } | Sort-Object -Unique)
    $stampSeen += @{ Rel = $rel; Sha8 = $sha8; Stamps = $vals; HasRelease = ($text.IndexOf('[RELEASE] ', [StringComparison]::Ordinal) -ge 0) }
  }
  $text = $null
}

$mode = $(if ($ExpectAll) { 'DEV positive control (-ExpectAll)' } elseif ($Capture) { 'CAPTURE kit (-Capture)' } else { 'USER kit absence' }) + $(if ($HaskellOnly) { ', Haskell markers only' } else { '' })
Write-Output ('[DEVTOOLS-SCAN] dir=' + $Dir + ' mode=' + $mode + ' binaries=' + $bins.Count + ' markers=' + $Markers.Count)
$binLines | ForEach-Object { Write-Output $_ }
Write-Output ''
Write-Output ('  {0,-32} {1,-5} {2,-6} {3,-5} {4}' -f 'marker', 'class', 'side', 'pass', 'hits (file:a=ascii,w=utf16le; a2,w2=old BABYGIRL_ prefix)')
$fail = 0
foreach ($mk in $Markers) {
  $h = $hits[$mk.M]
  # GONE: absent everywhere. REC: present in -Capture only. -ExpectAll: CAP + DEV present. -Capture: CAP present, DEV absent. User: CAP + DEV absent.
  $ok = if ($mk.C -eq 'GONE') { $h.Count -eq 0 } elseif ($mk.C -eq 'REC') { if ($Capture) { $h.Count -gt 0 } else { $h.Count -eq 0 } } elseif ($ExpectAll) { $h.Count -gt 0 } elseif ($Capture -and $mk.C -eq 'CAP') { $h.Count -gt 0 } else { $h.Count -eq 0 }
  if (-not $ok) { $fail++ }
  Write-Output ('  {0,-32} {1,-5} {2,-6} {3,-5} {4}' -f $mk.M, $mk.C, $mk.S, $(if ($ok) { 'ok' } else { 'FAIL' }), $(if ($h.Count) { ($h | Select-Object -Unique) -join ' ' } else { '-' }) + $(if (-not $ok) { '   <- ' + $mk.W } else { '' }))
}
Write-Output ''
$refused = @(); $stampNotes = @()
foreach ($s in $stampSeen) {
  if ($ExpectAll) { Write-Output ('[RELEASE-STAMP] info ' + $s.Rel + ' ' + $(if ($s.Stamps.Count) { $s.Stamps -join ' | ' } else { 'no stamp' }) + ' (not judged in -ExpectAll)'); continue }
  $why = ''
  if ($s.Stamps.Count -eq 0) {
    if (-not $s.HasRelease) {
      Write-Output ('[RELEASE-STAMP] n/a ' + $s.Rel + ': no stamp and no [RELEASE] code (built before the 2026-12-07 release stamp)')
      $stampNotes += ($s.Rel + '@' + $s.Sha8 + ' n/a(pre-stamp)'); continue
    }
    $why = 'no BG_RELEASE_STAMP, but the exe has the [RELEASE] code: the stamp is lost'
  } elseif ($s.Stamps.Count -gt 1) {
    $why = 'two different stamps (' + ($s.Stamps -join ' | ') + ')'
  } elseif ($s.Stamps[0] -notmatch '^n=([1-9]\d*) git=full$') {
    $why = $s.Stamps[0] + ': a release kit never ships n=0 (one version for every build); build from a full, non-shallow git clone'
  }
  if ($why) { $refused += ($s.Rel + ' ' + $why); Write-Output ('[RELEASE-STAMP] REFUSE ' + $s.Rel + ' ' + $why) }
  else { Write-Output ('[RELEASE-STAMP] ok ' + $s.Rel + ' ' + $s.Stamps[0]); $stampNotes += ($s.Rel + '@' + $s.Sha8 + ' ' + $s.Stamps[0]) }
}
if ($fail -or $refused.Count) {
  $parts = @(); if ($fail) { $parts += ($fail.ToString() + ' of ' + $Markers.Count + ' markers') }
  if ($refused.Count) { $parts += ('release stamp REFUSED (' + ($refused -join '; ') + ')') }
  Write-Output ('[DEVTOOLS-SCAN] FAIL: ' + ($parts -join ', ')); exit 1
}
# The stamp rides on the PASS line itself: the kit makers print only this verdict line, so R3 / R4 logs show the version
# that ships. Every reader matches the line's prefix only ("PASS: <n> of <m> markers"), so the suffix breaks none of them.
Write-Output ('[DEVTOOLS-SCAN] PASS: ' + $Markers.Count + ' of ' + $Markers.Count + ' markers' + $(if ($stampNotes.Count) { '; release stamp ' + ($stampNotes -join ', ') } else { '' })); exit 0
