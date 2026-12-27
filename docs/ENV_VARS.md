# Environment variables

Every environment variable that the viewer, its engine, its tests and its PowerShell / batch scripts
read, in one table. Python and shell scripts are not scanned (the scan covers `.hs`, C/C++, `.ps1`
and `.bat` files); the three `build_engine.sh` variables are listed by hand.
Most are developer and diagnostic knobs: a normal player sets none of them. Project features ship
turned ON; where a variable can turn a feature off, it is an opt-out (`=0` turns it off).

**Kind**: `opt-out` = on unless set to `0`; `opt-in` = off unless set (usually to `1`); `value` = a number,
path or name; `script input` = read by a `.ps1` / `.bat` script; `?` = read, but the kind was not
recognised from the code. **Default** for a `value` is the built-in one when the code shows it plainly.
**Audience**: `viewer` = read in every build; `dev build only` = read only in a developer build
(a normal build ignores it and says so in its log); `tests / selftests`, `dev tools`, `dev scripts`,
`launch scripts`, `Suite / dev scripts`; `system / toolchain` = a standard OS or toolchain variable;
`build script` = read by `build_engine.sh`, the engine build (listed by hand).

Kind, default and audience are worked out from the code by a script, so treat them as a guide and
read the code (the **Read in** column) before relying on one. `tools/env_vars_check.py` fails when
the code reads a variable this file does not list.

Totals: 1565 variables. By audience: Suite / dev scripts 1, dev build only 48, dev scripts 20, launch scripts 1, system / toolchain 19, tests / selftests 40, viewer 1436. By kind: ? 280, opt-in 389, opt-out 558, script input 21, value 317. The three `build script` rows below are listed by hand: they are not in these
totals or in **All variables**.

**Renamed 2026-12-16.** Every variable here was renamed to its `OPENGIRL_` name when the project became
OpenGirl. A setting still set under its pre-rename name (same suffix, old project-name prefix) is read when the
`OPENGIRL_` name is unset or empty; the `OPENGIRL_` name wins when both are set.

## Variables you might set

| Variable | Kind | Default | Audience | What it changes |
|---|---|---|---|---|
| `OPENGIRL_AUDIO` | opt-out | on (set 0 to turn off) | viewer | Audio (sounds and the media player). `0` runs with no audio worker. |
| `OPENGIRL_AV_BUDGET` | value | unlimited, or the saved setting | viewer | How many avatars are drawn in full; `0` = unlimited. Overrides the saved setting. |
| `OPENGIRL_CACHE_CAP_GB` | value | 35 | viewer | Size cap of the on-disk asset cache, in GB. |
| `OPENGIRL_CLANG` | value | the `clang.exe` beside `OPENGIRL_CLANGXX` | build script | Engine build (`build_engine.sh`): the C compiler. |
| `OPENGIRL_CLANGXX` | value | C:/ghcup/ghc/9.12.2/mingw/bin/clang++.exe | build script | Engine build (`build_engine.sh`): the C++ compiler. |
| `OPENGIRL_CRASH_CONSENT` | value | ask | viewer | Pre-answers the crash-report consent question for scripted runs, when no answer is saved yet. |
| `OPENGIRL_CREDS` | value | - | viewer | Path of a credential file for a scripted sign-in; such a launch counts as unattended. |
| `OPENGIRL_ELLIE_PROVIDER_CONFIG` | value | the file next to the viewer | viewer | Path of the Ellie assistant's provider config (see ellie-provider.json.example). |
| `OPENGIRL_ELLIE_PROVIDER_TOKEN` | value | - | viewer | API key for the OpenAI-style Ellie provider. Unset: Ellie makes no network attempt. Keep it out of files and logs. |
| `OPENGIRL_ELLIE_SCRIPTED_PROVIDER` | opt-in | off (set 1 to turn on) | viewer | Tests: `1` answers Ellie with a scripted provider instead of a real one. |
| `OPENGIRL_FIRSTRUN_CONSENT` | value | ask | viewer | Pre-answers the first-run consent question: `allowed` or `declined`. |
| `OPENGIRL_IMGUI_INI` | opt-out | on (set 0 to turn off) | viewer | Where the GUI keeps its panel layout. `0` uses the old per-run-folder imgui.ini instead. |
| `OPENGIRL_NETCAPTURE_PATH` | value | - | dev build only | Developer build: records the session's network traffic to this capture file. |
| `OPENGIRL_NINJA` | value | C:/tools/ninja.exe, else `ninja` on PATH | build script | Engine build (`build_engine.sh`): the ninja build tool. |
| `OPENGIRL_NONINTERACTIVE` | opt-in | off (set 1 to turn on) | viewer | `1` marks a launch as unattended: no sign-in chooser or camera guide opens by itself. |
| `OPENGIRL_PBR` | opt-out | on (set 0 to turn off) | viewer | Physically based (glTF) materials. `0` draws only the legacy material slots. |
| `OPENGIRL_PERF_LOG` | opt-in | off (set 1 to turn on) | viewer | `1` writes a per-frame performance trace (CSV). |
| `OPENGIRL_PERF_LOG_PATH` | value | a new perf_* file in the checkout's top folder | viewer | Where that performance trace is written. |
| `OPENGIRL_SUITE_CELL` | value | 9,19 | Suite / dev scripts | Suite: terminal character cell size `W,H` in pixels, used to size the Claude Code window. |
| `OPENGIRL_VACUUM_DIR` | value | the capture's .assets folder | viewer | Replay: the folder of recorded assets to read. |
| `BG_SUITE_CONFIG` | value | suite_config.local.env next to the script | dev scripts | Suite: path of the local Suite config file. |
| `ELLIE_NOPAUSE` | opt-in | off (set 1 to turn on) | launch scripts | Ellie setup and launch scripts: when set, they exit without pausing (for unattended callers). |

## System and toolchain variables read

Standard variables, not ours; listed so the checker can tell them apart.

| Variable | Read in |
|---|---|
| `ANTHROPIC_API_KEY` | `suite/tools/claude_launch.ps1` |
| `APPDATA` | `src/Audio/SoundCache.hs` (+5 more) |
| `CD` | an internal script (+2 more) |
| `COMPUTERNAME` | `app/OpenGirl.hs` (+14 more) |
| `COMSPEC` | an internal script (+1 more) |
| `ERRORLEVEL` | `launch_ellie.bat` (+9 more) |
| `GHCRTS` | `app/OpenGirl.hs` (+1 more) |
| `HOME` | `src/Audio/SoundCache.hs` |
| `HOSTNAME` | `src/Viewer/LoginMachine.hs` |
| `LOCALAPPDATA` | `engine/overlay_system.cpp` (+9 more) |
| `NUMBER_OF_PROCESSORS` | an internal script |
| `PATH` | `suite/tools/install_claude_code.ps1` (+16 more) |
| `ProgramFiles` | `src/Viewer/Ellie/Providers.hs` (+1 more) |
| `SSH_ORIGINAL_COMMAND` | an internal script |
| `SYSTEMROOT` | `suite/tools/open_claude_code.ps1` (+4 more) |
| `TEMP` | `tools/fetch_runtime_dlls.ps1` (+10 more) |
| `USERDOMAIN` | `test/Gate/Main.hs` (+3 more) |
| `USERNAME` | an internal script (+5 more) |
| `USERPROFILE` | `engine/blink_catcher.cpp` (+5 more) |
| `WINDIR` | `engine/overlay_system.cpp` (+1 more) |

## All variables

| Variable | Kind | Default | Audience | Read in |
|---|---|---|---|---|
| `OPENGIRL_ABORTEXIT` | opt-out | on (set 0 to turn off) | viewer | `engine/logq.cpp` |
| `OPENGIRL_ADAPTIVE_LOD` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/MeshCache.hs` (+1 more) |
| `OPENGIRL_ADDR_BINDING` | ? | - | viewer | `engine/gpu_forensics.cpp` |
| `OPENGIRL_ADMIT_JOURNAL` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/AvatarResidency.hs` |
| `OPENGIRL_ADMIT_TARGET_MS` | value | built in | viewer | `src/Viewer/Frame/PerfTrace.hs` |
| `OPENGIRL_ALLOW_PATCHED_RTS` | opt-in | off (set 1 to turn on) | dev scripts | `tools/arm_driver.ps1` |
| `OPENGIRL_ALPHAHIDE_EVERY` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ALPHA_CULL` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ALPHA_CULL_FORCE` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ALPHA_CULL_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ALPHA_SHADOW` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_ANGVEL_ENGINE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_ANIMATED_IBL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ANIMDUMP_OUT` | ? | - | dev build only | `engine/renderer_api.cpp` |
| `OPENGIRL_ANIMDUMP_PALS` | ? | - | dev build only | `engine/renderer_api.cpp` |
| `OPENGIRL_ANIMESH_ANIM` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/AnimeshAnim.hs` |
| `OPENGIRL_ANIMESH_DRAW` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.h` (+1 more) |
| `OPENGIRL_ANIMESH_OWN_SKELETON` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_ANIMFEED_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/AnimationState.hs` |
| `OPENGIRL_ANIMFEED_UUIDCACHE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/AnimUnitShadow.hs` |
| `OPENGIRL_ANIMPOSE_FAST` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/AnimationState.hs` |
| `OPENGIRL_ANIMPOSE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/AnimationState.hs` |
| `OPENGIRL_ANIMRESTART_LOG` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_ANIMRESTART_NEGCTL` | value | 0 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_ANIMRESTART_NEGCTL_FRAME` | value | 400 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_ANIMUNIT` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` (+1 more) |
| `OPENGIRL_ANIMUNIT_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/AnimUnitShadow.hs` |
| `OPENGIRL_ANIMUNIT_SHADOW` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/AnimUnitShadow.hs` |
| `OPENGIRL_ANIM_CACHE_CAP` | value | built in | viewer | `src/Viewer/AnimationCache.hs` |
| `OPENGIRL_ANIM_KEEPSELF` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TeleportHandler.hs` |
| `OPENGIRL_ANIM_REDRIVE` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_ANIM_REGISTRY` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/AnimationCache.hs` |
| `OPENGIRL_ANIM_THROTTLE` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_ANNOTATIONS_PATH` | ? | - | dev build only | `src/Viewer/AnnotationTool.hs` |
| `OPENGIRL_ARRLAT` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/ArrLat.hs` |
| `OPENGIRL_ATLAS_ASYNC_STAGING` | value | built in | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_BESTFIT` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_BUCKET` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_BUMPRETREAT` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_CARVE_COOLDOWN_MS` | ? | - | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_ATLAS_COMPACT` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_cache.cpp` (+1 more) |
| `OPENGIRL_ATLAS_COMPACT_FORCE` | opt-in | off (set 1 to turn on) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_COMPACT_INTERVAL` | value | built in | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_COMPACT_MB` | value | built in | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_COMPACT_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_COMPACT_ON_SHED` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_CONSOLIDATE` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_ATLAS_CONSOLIDATE_COST_KB` | ? | - | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_ATLAS_CONSOLIDATE_MB` | ? | - | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_ATLAS_CONSOLIDATE_MS` | ? | - | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_ATLAS_COPY_CHUNK_MB` | ? | 64 | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_COPY_FENCE` | value | built in | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_DERIVED_MAX_SHIPPED` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_FULL_LOG_MS` | value | built in | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_GAUGE_EVERY` | ? | - | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_ATLAS_GRANULE_ALIGN` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_GROW` | opt-out | on (set 0 to turn off) | viewer | `engine/sparse_atlas.h` |
| `OPENGIRL_ATLAS_GROW_BURST` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_GROW_TEX_HEADROOM_MB` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_HOLD_STARVE` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_ATLAS_HOLD_YIELD_AT_BUDGET` | opt-in | off (set 1 to turn on) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_ATLAS_IDLE_SHRINK` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_INDEX_FLOOR` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_INDEX_LOAD_KEEP` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_PRESS_BOUND` | opt-out | on (set 0 to turn off) | viewer | `engine/renderer_api.cpp` |
| `OPENGIRL_ATLAS_RECOMMIT_ON_FULL` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_RELEASE_BURST` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_RELOCATE` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_RELOC_ENQUEUE_MAX` | ? | - | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_ATLAS_RELOC_HOLD_MB` | ? | 24 | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_RELOC_MOVES_PER_FLUSH` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_RELOC_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_RELOC_STANDALONE_AFTER` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_RELOC_TRIES` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_SHRINK` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_SMALL_INDEX_VA` | value | built in | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_SMALL_TEX_HEADROOM` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_STAGE_LEDGER` | opt-in | off (set 1 to turn on) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_TESTCAP_MB` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_TEST_MB` | value | built in | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_TEX_RESERVE_MB` | ? | - | viewer | `engine/vram_scale.cpp` |
| `OPENGIRL_ATLAS_TWOENDED` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_UNBIND_HOLD` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATLAS_VA_FROM_BUDGET` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_ATM_HOIST` | ? | - | viewer | `engine/deferred_renderer.cpp` |
| `OPENGIRL_ATTACHDIST` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_ATTACH_BASE_ORDER` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_resolve.cpp` (+1 more) |
| `OPENGIRL_ATTACH_CACHE_CAP` | value | built in | viewer | `src/Viewer/TeleportHandler.hs` |
| `OPENGIRL_ATTACH_CACHE_TTL` | value | built in | viewer | `src/Viewer/TeleportHandler.hs` |
| `OPENGIRL_ATTACH_ERASE_FAST` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ATTACH_ERASE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ATTACH_FOLLOW` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ATTACH_ID_SABOTAGE` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ATTACH_LIVE` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_ATTACH_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_ATTACH_ORACLE_AV` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_ATTACH_ORACLE_NEG_LAG` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ATTACH_ORACLE_NEG_YAW` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_ATTACH_PROBE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` (+2 more) |
| `OPENGIRL_AUDIO` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_AUTODUMP` | ? | - | viewer | `engine/hang_watchdog.cpp` (+1 more) |
| `OPENGIRL_AUTOUPDATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/BetaUpdate.hs` |
| `OPENGIRL_AUTOVACUUM` | opt-out | on (set 0 to turn off) | dev build only | `src/Viewer/AssetVacuum.hs` |
| `OPENGIRL_AUTO_ORBIT` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_AUTO_TP` | opt-out | on (set 0 to turn off) | viewer | `app/ImportSelftest.hs` (+10 more) |
| `OPENGIRL_AUTO_TP_DESTS` | script input | - | viewer | `src/Viewer/Frame/AutoTP.hs` (+8 more) |
| `OPENGIRL_AUTO_TP_FORCE_HANDLE` | ? | - | tests / selftests | `test/Gate/Main.hs` |
| `OPENGIRL_AUTO_TP_FORCE_X` | ? | - | tests / selftests | `test/Gate/Main.hs` |
| `OPENGIRL_AUTO_TP_FORCE_Y` | ? | - | tests / selftests | `test/Gate/Main.hs` |
| `OPENGIRL_AUTO_TP_FORCE_Z` | ? | - | tests / selftests | `test/Gate/Main.hs` |
| `OPENGIRL_AUTO_TP_FUTURE` | ? | - | tests / selftests | `test/Gate/Main.hs` |
| `OPENGIRL_AUTO_TP_INTERVAL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` (+3 more) |
| `OPENGIRL_AUTO_TP_JITTER` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/AutoTP.hs` (+1 more) |
| `OPENGIRL_AUTO_TP_MAX` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/ViewerStateInit.hs` (+2 more) |
| `OPENGIRL_AVADM` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/AvatarAdmitFFI.hs` |
| `OPENGIRL_AVATAR_BODY_REQUIRED` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_AVATAR_CLOSURE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/AvatarClosure.hs` |
| `OPENGIRL_AVATAR_LOAD_GATE` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_AVATAR_SLOT_FEED` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/AvatarSlot.hs` |
| `OPENGIRL_AVLOAD` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/AvatarResidency.hs` |
| `OPENGIRL_AVLOAD_RESTORE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/AvatarResidency.hs` |
| `OPENGIRL_AVMOTION` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_AVSLOT_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/AvatarSlot.hs` |
| `OPENGIRL_AVWAIT` | opt-out | on (set 0 to turn off) | viewer | `engine/avatar_wait.cpp` |
| `OPENGIRL_AVWAIT_CAPINHERIT` | opt-out | on (set 0 to turn off) | viewer | `engine/avatar_wait.cpp` |
| `OPENGIRL_AVWAIT_STALL` | opt-out | on (set 0 to turn off) | viewer | `engine/avatar_wait.cpp` |
| `OPENGIRL_AVWAIT_TEXSHED` | opt-out | on (set 0 to turn off) | viewer | `engine/avatar_wait.cpp` |
| `OPENGIRL_AVXF_FRESH` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_AV_BUDGET` | value | unlimited, or the saved setting | viewer | `src/Viewer/Frame/AvatarBudget.hs` (+1 more) |
| `OPENGIRL_AV_BUDGET_ABAB` | ? | - | viewer | `src/Viewer/Frame/AvatarBudget.hs` |
| `OPENGIRL_AV_BUDGET_CADENCE` | value | built in | viewer | `src/Viewer/Frame/AvatarBudget.hs` |
| `OPENGIRL_AV_BUDGET_HYST` | value | built in | viewer | `src/Viewer/Frame/AvatarBudget.hs` |
| `OPENGIRL_AV_INTERP` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_A_BUCKET_MS` | value | built in | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_BACKFACE_CULL` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_context.h` |
| `OPENGIRL_BAKE_ALPHA_CUTOFF` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_BAKE_ALPHA_MASK` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_BAKE_ANY_SOURCE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_BAKE_CONCURRENCY` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_BAKE_INVIS_CULL` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_BAKE_OVERCAP` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_BANDCACHE_DIR` | ? | - | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_BANDCACHE_MB` | value | 256.0 | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_BANDCACHE_VERIFY` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_BANDS_OWN_DISTANCE` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_BANDTIME` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_BAND_VRAM_BUDGET_MB` | value | built in | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_BATCHHYD` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_BATCHHYD_CHUNK` | value | built in | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_BATCHHYD_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_BATCHSYNC_LOG` | opt-in | off (set 1 to turn on) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_BC7_DISABLE` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_BC7_PARK_MB` | value | built in | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_BENCH_DRAIN_PROCS` | script input | - | dev scripts | an internal script |
| `OPENGIRL_BENCH_LOCK` | script input | - | dev scripts | `tools/qc_local.ps1` |
| `OPENGIRL_BENCH_LOCK_PATH` | script input | - | dev scripts | an internal script |
| `OPENGIRL_BENCH_LOCK_PID` | value | built in | dev scripts | `tools/agent_leg_launch.ps1` (+1 more) |
| `OPENGIRL_BENCH_VIEWER_PROC` | script input | - | dev scripts | an internal script |
| `OPENGIRL_BENTO_META_INCR` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_BENTO_META_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_BLACK_FACE_SKIP` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_BLINK` | opt-out | on (set 0 to turn off) | dev build only | `engine/blink_catcher.cpp` |
| `OPENGIRL_BLINKSET` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_BLINK_DIR` | ? | - | dev build only | `engine/blink_catcher.cpp` |
| `OPENGIRL_BLINK_EVERY` | ? | - | dev build only | `engine/blink_catcher.cpp` |
| `OPENGIRL_BLINK_HOLD` | value | built in | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_BLINK_OVERLAY` | opt-out | on (set 0 to turn off) | dev build only | `engine/blink_catcher.cpp` |
| `OPENGIRL_BLINK_RING` | ? | - | dev build only | `engine/blink_catcher.cpp` |
| `OPENGIRL_BLINK_TEST_DUMP_AT` | value | built in | dev build only | `engine/blink_catcher.cpp` |
| `OPENGIRL_BLURFIX` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` (+1 more) |
| `OPENGIRL_BLURFIX_WITNESS` | opt-in | off (set 1 to turn on) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_BMAP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/BottleneckMap.hs` |
| `OPENGIRL_BODYROT_LOG` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_BORDERLESS` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_BOX_CONFIG` | script input | - | dev scripts | an internal script |
| `OPENGIRL_BUFFER_POOL_CAP_MB` | value | built in | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_C1FIX` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_graph.cpp` |
| `OPENGIRL_C1PRECULL` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_C1PRECULL_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_C1PRECULL_ORACLE_EVERY` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_C1_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/scene_graph.cpp` |
| `OPENGIRL_CACHEMISS_TYPE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_CACHE_CAP_GB` | value | 35 | viewer | `src/Viewer/DiskCacheCap.hs` (+1 more) |
| `OPENGIRL_CACHE_DIAG` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CACHE_RESERVE_GB` | value | built in | viewer | `engine/ladder_cache_policy.h` (+2 more) |
| `OPENGIRL_CAMTRACE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/PerfTrace.hs` |
| `OPENGIRL_CAMWALL` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/CameraWall.hs` |
| `OPENGIRL_CAMWALL_CEILINGS` | opt-in | off (set 1 to turn on) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_CAM_SETTLE` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CAM_SETTLE_DIV` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CAM_SETTLE_FLOOR` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CAM_SETTLE_MAXFRAMES` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CAM_STRESS` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CAM_STRESS_EYE_M` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CAM_WAVE` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CAM_WAVE_FRAMECLOCK` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CAPTURE_AT_FRAME` | value | 0 | dev build only | `engine/vk_engine.cpp` |
| `OPENGIRL_CAPTURE_DIR` | ? | - | dev build only | `engine/vk_engine.cpp` |
| `OPENGIRL_CHEST_DIAG` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_CHILD_HOME_HANDLE` | ? | - | viewer | `src/Viewer/ChildRegions.hs` |
| `OPENGIRL_CHILD_PROBE` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CHILD_REGIONS` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/ChildRegions.hs` |
| `OPENGIRL_CHUNK_ASYNC` | opt-out | on (set 0 to turn off) | viewer | `engine/chunkasync.h` |
| `OPENGIRL_CHUNK_ASYNC_SABOTAGE` | opt-in | off (set 1 to turn on) | viewer | `engine/chunkasync.h` |
| `OPENGIRL_CHUNK_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/chunkasync.h` |
| `OPENGIRL_CHUNK_ORACLE_PATH` | ? | - | viewer | `engine/chunkasync.h` |
| `OPENGIRL_CIRCUIT_HEALTH` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/CircuitHealth.hs` |
| `OPENGIRL_CLOTHING_ALPHA` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_CLOUD_DRAWN` | opt-out | on (set 0 to turn off) | tests / selftests | `src/Viewer/CloudParticleTest.hs` |
| `OPENGIRL_CLOUD_GRACE_FRAMES` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CLOUD_PLACEHOLDER` | opt-out | on (set 0 to turn off) | tests / selftests | `src/Viewer/CloudParticleTest.hs` |
| `OPENGIRL_COLLECT_ARRIVALS` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/CollectArrivals.hs` |
| `OPENGIRL_COLLECT_ARRIVAL_CAP` | value | built in | viewer | `src/Viewer/Frame/CollectArrivals.hs` |
| `OPENGIRL_COLLECT_CPP` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_CPP_NEGCTL` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_CPP_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_DRIFT_ORACLE` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_GROWTH` | value | 64 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_INCR` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_INFRUSTUM_DRIFT_ORACLE` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_INFRUSTUM_FULL_EVERY` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_INFRUSTUM_INCR` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_INFR_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/CollectInfr.hs` |
| `OPENGIRL_COLLECT_INFR_ORACLE_EVERY` | value | 0 | viewer | `src/Viewer/Frame/CollectInfr.hs` |
| `OPENGIRL_COLLECT_INFR_PACK` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/CollectInfr.hs` |
| `OPENGIRL_COLLECT_JOURNAL` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_JOURNAL_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_JOURNAL_ORACLE` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_LOUD_K` | value | 2 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_ORACLE_SLICE` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_OVERFLOW_RESEED` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_OVERFLOW_RESEED_GAP` | value | 60 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_PROFILE2` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_SETTLE_WINDOW` | value | 240 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_SHARD` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_STAMP_GATE` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_COLLECT_STRUCT_THRESH` | value | 16 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_TRIGGER_V2` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_COLLECT_VECTOR` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CONFIG_WATCH_ASYNC` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/ConfigWatch.hs` |
| `OPENGIRL_CRASH_CONSENT` | value | ask | viewer | `src/Viewer/GUI/CrashConsent.hs` |
| `OPENGIRL_CRASH_HEAP_REFRESH` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CREATOR_LODS_OUT` | opt-out | on (set 0 to turn off) | viewer | `engine/evict_stage.cpp` |
| `OPENGIRL_CREDS` | value | - | viewer | `app/ImportSelftest.hs` (+2 more) |
| `OPENGIRL_CROWD_FULL_K` | value | 12 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CROWD_LOD` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CSHARD_ARRIVAL_FIX` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CTLARM` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CTLARM_TEST` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_CTLFLAGS_LOG` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_CULLRELOC` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLRELOC_IDX_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLRELOC_IDX_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLRELOC_LIDIDX` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLRELOC_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLRELOC_NF_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLRELOC_NF_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLSORT_BUCKET` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLSORT_INCR` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLSORT_MT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLSORT_MT_MIN` | value | built in | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLSORT_MT_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLSORT_MT_ORACLE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLSORT_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLSORT_ORACLE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLSORT_RELOC` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULLSORT_RELOC_FORCE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULL_HYST_K` | value | built in | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_CULL_HYST_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_CULL_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CULL_ORACLE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_CV_REST_ROT` | opt-out | on (set 0 to turn off) | viewer | `engine/anim_solve.cpp` (+1 more) |
| `OPENGIRL_DBUF_EOD_AUTH` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_DECIMATOR_TIER` | ? | - | viewer | `engine/mesh_decimate.cpp` |
| `OPENGIRL_DECIM_PROBE` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_DECIM_PROBE_AVATARS` | ? | - | viewer | `engine/decim_pixel_probe.inl` |
| `OPENGIRL_DECIM_PROBE_DIR` | ? | - | viewer | `engine/decim_pixel_probe.inl` |
| `OPENGIRL_DECIM_PROBE_EVERY` | opt-in | off (set 1 to turn on) | viewer | `engine/decim_pixel_probe.inl` |
| `OPENGIRL_DECIM_PROBE_FROM` | opt-in | off (set 1 to turn on) | viewer | `engine/decim_pixel_probe.inl` |
| `OPENGIRL_DECIM_PROBE_MAX` | ? | - | viewer | `engine/decim_pixel_probe.inl` |
| `OPENGIRL_DECIM_PROBE_SAVE` | opt-in | off (set 1 to turn on) | viewer | `engine/decim_pixel_probe.inl` |
| `OPENGIRL_DECIM_PROBE_SPLIT` | ? | - | viewer | `engine/decim_pixel_probe.inl` |
| `OPENGIRL_DECIM_PROBE_VOID_AT` | opt-in | off (set 1 to turn on) | viewer | `engine/decim_pixel_probe.inl` |
| `OPENGIRL_DECODE_FULLRES` | ? | - | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_DEDUP_HALFEDGE` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_DEDUP_TICK` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_DEDUP_VERBATIM` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_decode.cpp` (+2 more) |
| `OPENGIRL_DEFER_DESTROY_BUDGET` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_DELTA_ON_MISS` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_DELTA_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_DEMOTE_PROMOTE_GRACE` | value | built in | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_DEVICE_LOST_GRACE_MS` | ? | 8000 | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_DEV_ROOT` | value | - | viewer | `src/Viewer/DevRoot.hs` |
| `OPENGIRL_DIAG_GBUF_POSITION32` | ? | - | viewer | `engine/deferred_renderer.cpp` |
| `OPENGIRL_DIAG_TERRAIN_CASTER_OFF` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_DISKCAP_FASTWALK` | ? | - | viewer | `src/Viewer/DiskCacheCap.hs` |
| `OPENGIRL_DJ_WORKER_UNAVAILABLE` | opt-in | off (set 1 to turn on) | viewer | `app/DjBroadcastClientSelftest.hs` (+1 more) |
| `OPENGIRL_DLBSPLIT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_DLBSPLIT_EVERY` | value | built in | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_DLBSPLIT_TAILMS` | value | built in | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_DLB_DIRTYLAZY` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_DLPSPLIT_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/PerfTrace.hs` |
| `OPENGIRL_DLSPLIT` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_DPAPI` | ? | - | tests / selftests | `test/Gate/Main.hs` |
| `OPENGIRL_DP_MAPSLICE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/ProtectStage.hs` |
| `OPENGIRL_DP_RELOCATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/ProtectStage.hs` |
| `OPENGIRL_DP_RELOCATE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/ProtectStage.hs` |
| `OPENGIRL_DP_RELOCATE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/ProtectStage.hs` |
| `OPENGIRL_DRAWBUDGET_PROTECT` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_DRAWBUILD_SHADOW` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_DRAWLIST_DELTA` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_DRAWLOOP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/DrawLoopFFI.hs` |
| `OPENGIRL_DRAWLOOP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/DrawLoopFFI.hs` |
| `OPENGIRL_DRAWLOOP_ORACLE_EVERY` | ? | - | viewer | `src/Viewer/DrawLoopFFI.hs` |
| `OPENGIRL_DRAWLOOP_PARITY` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_DRAWLOOP_PROFILE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_DRAWLOOP_PROFILE_EVERY` | ? | - | viewer | `src/Viewer/DrawLoopFFI.hs` |
| `OPENGIRL_DRAWRANGE_GUARD` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` (+1 more) |
| `OPENGIRL_DRAWREC_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawRecOracle.hs` |
| `OPENGIRL_DRAWSET` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_DRAW_DIST` | ? | - | tests / selftests | `test/Gate/Main.hs` |
| `OPENGIRL_DRAW_GATE_CLASSIFIED` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_EEP` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_ELLIE_LIVE_OAUTH_GATE` | opt-in | off (set 1 to turn on) | tests / selftests | `test/EllieConversation/Main.hs` |
| `OPENGIRL_ELLIE_PROVIDER_CONFIG` | value | the file next to the viewer | viewer | `run.bat` (+3 more) |
| `OPENGIRL_ELLIE_PROVIDER_TOKEN` | value | - | viewer | `launch_ellie.bat` (+4 more) |
| `OPENGIRL_ELLIE_SCRIPTED_PROVIDER` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Ellie.hs` (+3 more) |
| `OPENGIRL_ENGDIST_REPBOOST` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_ENGINE_COPYSET_NEGCTL` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_ENGINE_J2C` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_ENGINE_MESH_DECODE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_ENGINE_PARREC` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_ENGINE_THREAD` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_ENGINE_THREAD_NEGCTL` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_ENGTHR_WAIT_MS` | value | 1000.0 | viewer | `engine/engthr_wait.h` |
| `OPENGIRL_ENTSLIM` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_EOD_DRAWREC` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_EOD_GATE` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_EOD_LASTVIS_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_EOD_SUBMIT` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_EVCUT` | opt-out | on (set 0 to turn off) | viewer | `engine/evict_stage.cpp` |
| `OPENGIRL_EVICTGATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICTGATE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICTSPLIT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICTSPLIT_EVERY` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_CPP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/EvictTier.hs` |
| `OPENGIRL_EVICT_CPP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/EvictTier.hs` |
| `OPENGIRL_EVICT_CPP_ORACLE` | value | 0 | viewer | `src/Viewer/EvictTier.hs` |
| `OPENGIRL_EVICT_DELTA` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_EVICT_FIREGATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_GRACEGATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_GRACE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_HEADROOM_PAUSE_YIELD` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` (+1 more) |
| `OPENGIRL_EVICT_HOLD` | opt-out | on (set 0 to turn off) | viewer | `engine/renderer_types.h` |
| `OPENGIRL_EVICT_INCR` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_INCR_FULL_EVERY` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_LOG_LEAN` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_EVICT_OTHER` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_PROFILE2` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` (+2 more) |
| `OPENGIRL_EVICT_PROFILE2_WIN` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_STAGE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/EvictStageRun.hs` |
| `OPENGIRL_EVICT_STAGE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/EvictStageRun.hs` |
| `OPENGIRL_EVICT_STAGE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/EvictStageRun.hs` |
| `OPENGIRL_EVICT_TEL120` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_VISWIN` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_VISWIN_ORACLE_EVERY` | ? | - | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_VRAM_HEADROOM` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_EVICT_VRAM_HEADROOM_FRAC` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_FB1S` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FB1S_OVL` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBBUILD_MATCACHE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBBUILD_MATCACHE_DIAG` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBBUILD_SUBLIST` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBBUILD_SUBLIST_REFRESH_DIAG` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBBUILD_SUBLIST_REFRESH_NEGCTL` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBR4` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBR4C1` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBR4_NEGCTL` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBR4_UNION` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBR4_UNION_FOLD` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBSORT_FAST` | ? | 1 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBSORT_NEGCTL` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBSORT_ORACLE_EVERY` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FBTOUCH_BACKSTOP` | value | built in | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_FBTOUCH_DELTA` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_FBTOUCH_DELTA_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_FBTOUCH_DELTA_SHADOW` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_FEEDBUILD` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/FeedBuildFFI.hs` |
| `OPENGIRL_FEEDBUILD_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/FeedBuildFFI.hs` |
| `OPENGIRL_FEEDBUILD_ORACLE_EVERY` | value | 0 | viewer | `src/Viewer/FeedBuildFFI.hs` |
| `OPENGIRL_FEEDBUILD_PROFILE_EVERY` | value | 17 | viewer | `src/Viewer/FeedBuildFFI.hs` |
| `OPENGIRL_FG1_UI_OBSERVE` | opt-in | off (set 1 to turn on) | viewer | `engine/ui_frost_observe.h` |
| `OPENGIRL_FGN_CULPRIT` | opt-out | on (set 0 to turn off) | dev scripts | an internal script |
| `OPENGIRL_FILL` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/VramFill.hs` (+1 more) |
| `OPENGIRL_FILL_LAG` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/VramFill.hs` (+1 more) |
| `OPENGIRL_FILL_LAG_K` | value | 60 | viewer | `src/Viewer/Frame/VramFill.hs` |
| `OPENGIRL_FILL_LAG_TIMEOUT` | value | 600 | viewer | `src/Viewer/Frame/VramFill.hs` |
| `OPENGIRL_FIRSTGATE_PRICE` | opt-out | on (set 0 to turn off) | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_FIRSTGATE_PRICE_CSV` | ? | - | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_FIRSTRUN_CONSENT` | value | ask | viewer | `src/Viewer/Config.hs` |
| `OPENGIRL_FITMESH_DIAG` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_FOCUS_UUIDS` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_FOLLOWGATHER` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_resolve.cpp` |
| `OPENGIRL_FOLLOWGATHER_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/scene_resolve.cpp` |
| `OPENGIRL_FOLLOWGATHER_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/scene_resolve.cpp` |
| `OPENGIRL_FOLLOWPREP` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FOLLOWPREP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FOLLOWPREP_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FORCE_ANNOT_ON` | opt-in | off (set 1 to turn on) | dev build only | `app/OpenGirl.hs` |
| `OPENGIRL_FORCE_FULL_EVERY` | value | built in | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_FORCE_INCR` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_FPS_CAP` | value | 0.0 | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_FPS_PANEL_LOG` | opt-in | off (set 1 to turn on) | viewer | `engine/overlay_system.cpp` |
| `OPENGIRL_FP_RELOCATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/FrustSplit.hs` |
| `OPENGIRL_FP_RELOCATE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/FrustSplit.hs` |
| `OPENGIRL_FP_RELOCATE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/FrustSplit.hs` |
| `OPENGIRL_FRAMEPREP` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_FRAMEPREP_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_FRAMEPREP_PROFILE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_FRAME_PAD_MS` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_FRESHLIDS_BEHAVIOR` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_FRTEX_PERIODIC_FULL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/FrTexRoll.hs` |
| `OPENGIRL_FRTEX_RELOCATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/FrustSplit.hs` |
| `OPENGIRL_FRTEX_RELOCATE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/FrustSplit.hs` |
| `OPENGIRL_FRTEX_RELOCATE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/FrustSplit.hs` |
| `OPENGIRL_FRUSTQ_SNAP` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FRUSTSETS` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_FRUSTSETS_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FRUSTSETS_ORACLE` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FRUSTSPLIT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/FrustSplit.hs` |
| `OPENGIRL_FRUSTUM_MARGIN` | value | built in | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_FRUSTUM_QUERY_EVERY` | value | built in | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_FRUSTUM_TEX_EVICT` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_FRUSTWALK_MT` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FRUSTWALK_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FRUSTWALK_ORACLE_EVERY` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_FRUST_EPS` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_FRUST_EPS_DEG` | value | built in | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_FRUST_EPS_M` | value | built in | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_FRUST_EPS_MAXFRAMES` | value | built in | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_FRUST_FULL_EVERY` | value | built in | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_FRUST_GRACE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_FRUST_GRACE_HIWATER` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_FRUST_GRACE_S` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_FRUST_MEMB_DELTA` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_FRUST_SELF_SCHED` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_FRUST_TEX_DELTA` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_FRUST_TEX_EVERY` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_FRUST_TEX_FULL_EVERY` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_FSPAN_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_FUTURE` | ? | - | tests / selftests | `test/Gate/Main.hs` |
| `OPENGIRL_FXAA` | opt-out | on (set 0 to turn off) | viewer | `engine/post_processing.cpp` |
| `OPENGIRL_FXAA_EDGE` | value | built in | viewer | `engine/post_processing.cpp` |
| `OPENGIRL_FXAA_SUBPIX` | value | built in | viewer | `engine/post_processing.cpp` |
| `OPENGIRL_GATE_NEGCTL` | script input | - | dev scripts | `tools/qc_local.ps1` |
| `OPENGIRL_GC_OFFHEAP_BUDGET_MB` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_GC_SYNC_MS` | value | built in | viewer | `src/Viewer/Frame/GcSyncWitness.hs` |
| `OPENGIRL_GDIST_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_GDIST_ORACLE_NEG` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_GDIST_XLATE` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_GENGATE_OLD` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` (+2 more) |
| `OPENGIRL_GENLOD` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decimate.cpp` |
| `OPENGIRL_GENLOD_BANDSHARE` | value | 0.0 | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_GENLOD_ERRMM` | value | 0.0 | viewer | `engine/mesh_decode.cpp` (+1 more) |
| `OPENGIRL_GENLOD_ERRPX` | value | 0.0 | viewer | `engine/mesh_decode.cpp` (+1 more) |
| `OPENGIRL_GENLOD_FORCECPU` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_decimate.cpp` |
| `OPENGIRL_GENLOD_FRAC` | value | built in | viewer | `engine/mesh_decimate.cpp` |
| `OPENGIRL_GENLOD_FRAC2` | value | built in | viewer | `engine/mesh_decimate.cpp` |
| `OPENGIRL_GENLOD_GPU` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decimate_gpu.cpp` |
| `OPENGIRL_GENLOD_JOINTWELD` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decimate.cpp` |
| `OPENGIRL_GENLOD_OP` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decode.cpp` (+1 more) |
| `OPENGIRL_GENLOD_REPTABLE_MULT` | value | built in | viewer | `engine/mesh_decimate_gpu.cpp` |
| `OPENGIRL_GENLOD_RIM` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decode.cpp` (+2 more) |
| `OPENGIRL_GENLOD_THETA` | value | built in | viewer | `engine/mesh_decimate.cpp` |
| `OPENGIRL_GENLOD_THETA2` | value | built in | viewer | `engine/mesh_decimate.cpp` |
| `OPENGIRL_GENLOD_WELD_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_decimate.cpp` |
| `OPENGIRL_GENMEMO` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_GEOMETRY_ORACLE_DIR` | opt-in | off (set 1 to turn on) | dev build only | `src/Viewer/GeometryOracle.hs` (+2 more) |
| `OPENGIRL_GEOMETRY_ORACLE_INTERVAL_SEC` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_GEOMETRY_ORACLE_RATE` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_GEOMETRY_ORACLE_SCHEDULED_MARKERS` | opt-in | off (set 1 to turn on) | dev build only | `src/Viewer/MarkerSchedule.hs` (+1 more) |
| `OPENGIRL_GHOST_SWEEP` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_GLTF_CACHE_CAP` | value | built in | viewer | `src/Viewer/GLTFMaterialCache.hs` (+1 more) |
| `OPENGIRL_GOLD_HIGHLIGHT_ITER` | ? | - | viewer | `src/Viewer/GoldHighlight.hs` |
| `OPENGIRL_GOV_ATLAS_DRIFT` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_GOV_DRAWN_STAMP` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_GOV_FRESH_BASE` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` (+1 more) |
| `OPENGIRL_GOV_ONE_HEAP` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_GOV_RAISE_DWELL` | ? | - | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_GOV_SKIN_STAMP` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_GPLT_BATCH` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_GPUMEM_WITNESS` | opt-out | on (set 0 to turn off) | dev scripts | `tools/agent_leg_launch.ps1` |
| `OPENGIRL_GPU_CHECKPOINTS` | ? | - | viewer | `engine/gpu_forensics.cpp` |
| `OPENGIRL_GPU_SKIN_SPLIT` | opt-out | on (set 0 to turn off) | viewer | `engine/deferred_renderer.cpp` (+4 more) |
| `OPENGIRL_GPU_WITNESS` | opt-out | on (set 0 to turn off) | dev scripts | `tools/agent_leg_launch.ps1` |
| `OPENGIRL_GQWIT` | ? | - | viewer | `engine/gpu_forensics.cpp` |
| `OPENGIRL_GRPBUILD_NOCOPY` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_GRPBUILD_NOCOPY_NEGCTL` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_HANGWD_ARM_FRAMES` | ? | - | viewer | `engine/hang_watchdog.cpp` |
| `OPENGIRL_HANGWD_DIR` | ? | - | viewer | `engine/hang_watchdog.cpp` (+2 more) |
| `OPENGIRL_HANGWD_DUMP` | ? | - | viewer | `engine/hang_watchdog.cpp` |
| `OPENGIRL_HANGWD_FULL` | ? | - | viewer | `engine/hang_watchdog.cpp` |
| `OPENGIRL_HANGWD_SEC` | ? | - | viewer | `engine/hang_watchdog.cpp` |
| `OPENGIRL_HARNESS_FRAME` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_HARNESS_FRAME_SCAN_MAX` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_HARNESS_X` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_HARNESS_Y` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_HDR_CAPTURE` | opt-in | off (set 1 to turn on) | dev build only | `engine/post_processing.h` |
| `OPENGIRL_HEADGUARD` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_HEADGUARD_PAIR2` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_HEAP_AUDIT` | opt-in | off (set 1 to turn on) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_HIDE_UNTEXTURED` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_HIGHLIGHT_OUTLINE_ONLY` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/GoldHighlight.hs` |
| `OPENGIRL_HIGHLIGHT_UUIDS` | ? | - | viewer | `src/Viewer/GoldHighlight.hs` |
| `OPENGIRL_HILITE_AVATARS` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_HILITE_BIAS` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_HIZBAND` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_HIZIDX` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_HIZNP` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_HIZNP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_HIZ_AGEEVICT` | opt-out | on (set 0 to turn off) | viewer | `engine/blink_catcher.cpp` (+1 more) |
| `OPENGIRL_HIZ_MIP0` | opt-out | on (set 0 to turn off) | viewer | `engine/blink_catcher.cpp` (+1 more) |
| `OPENGIRL_HIZ_NEARGUARD` | opt-out | on (set 0 to turn off) | viewer | `engine/blink_catcher.cpp` (+1 more) |
| `OPENGIRL_HIZ_NEARPOINT` | opt-out | on (set 0 to turn off) | viewer | `engine/blink_catcher.cpp` (+1 more) |
| `OPENGIRL_HIZ_TILE_ANCHOR` | opt-out | on (set 0 to turn off) | viewer | `engine/blink_catcher.cpp` (+1 more) |
| `OPENGIRL_HIZ_TILE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_HOSTEVICT_ONFULL` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_HOST_ATLAS_PREWARM` | opt-out | on (set 0 to turn off) | viewer | `engine/host_atlas.cpp` |
| `OPENGIRL_HOST_ATLAS_UMA_DEVTYPE` | opt-out | on (set 0 to turn off) | viewer | `engine/host_atlas.cpp` |
| `OPENGIRL_HOST_SPILL` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_HOVERTEXT` | opt-out | on (set 0 to turn off) | viewer | `engine/renderer_c_api.cpp` |
| `OPENGIRL_HOVER_DEBUG` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_HTTP_HOST_LIMIT` | value | built in | viewer | `src/Viewer/HttpThrottle.hs` |
| `OPENGIRL_HUDCACHE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/HudCache.hs` |
| `OPENGIRL_HUDCACHE_RD_WARN_MS` | value | 0 | viewer | `src/Viewer/HudCacheRead.hs` |
| `OPENGIRL_HUDKILL_TOMBSTONE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/HudKill.hs` |
| `OPENGIRL_HUD_DIAG` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/HudRender.hs` |
| `OPENGIRL_HUD_PREDICT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/HudPredict.hs` |
| `OPENGIRL_HUD_TOUCH_REPLAY` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/HudTouchDefer.hs` |
| `OPENGIRL_HUNG_DUMP` | opt-out | on (set 0 to turn off) | dev scripts | `tools/hung_dump.ps1` (+1 more) |
| `OPENGIRL_IL_DELETE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/ILDelete.hs` |
| `OPENGIRL_IMAGE_FREELIST` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` (+1 more) |
| `OPENGIRL_IMGUI_INI` | opt-out | on (set 0 to turn off) | viewer | `engine/overlay_system.cpp` |
| `OPENGIRL_IMPORT` | ? | - | viewer | `app/ImportSelftest.hs` (+1 more) |
| `OPENGIRL_IMPORT_ROOT` | ? | - | viewer | `app/ImportSelftest.hs` (+1 more) |
| `OPENGIRL_INC5_MARSHAL` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_INDEX_ATLAS_MB` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_INDOOR_FILL` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/IndoorVolumes.hs` |
| `OPENGIRL_INDOOR_SKY_K` | value | built in | viewer | `src/Viewer/IndoorVolumes.hs` |
| `OPENGIRL_INDOOR_VOLUMES` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/IndoorVolumes.hs` |
| `OPENGIRL_INSERT_W` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_INTERIM_MAJOR_GC` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_INVBIND_COLD` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_INVBIND_IMMUT` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_INVBIND_INSTRUMENT` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_INVBIND_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_INVBIND_POOL_MB` | value | built in | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_INV_FULLLOAD` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/InventoryHandler.hs` |
| `OPENGIRL_INV_INCR` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/GUI/PanelState.hs` |
| `OPENGIRL_INV_PRELOAD` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/InventoryHandler.hs` |
| `OPENGIRL_J2C_ASYNC` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_J2C_BP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_J2C_DECODE_BUDGET_MB` | ? | - | viewer | `engine/j2c_decode.cpp` |
| `OPENGIRL_J2C_DECODE_THREADS` | value | built in | viewer | `engine/j2c_decode.cpp` (+1 more) |
| `OPENGIRL_JLKILL` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_JOBPOOL_STATS` | opt-out | on (set 0 to turn off) | viewer | `engine/job_system.cpp` |
| `OPENGIRL_JOBPROBE` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_JOBPROBE_EVERY` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_JOBSYS_SELFTEST` | ? | - | viewer | `engine/job_system.cpp` |
| `OPENGIRL_JOBSYS_SYNTH_OVL` | opt-in | off (set 1 to turn on) | viewer | `engine/job_system.cpp` |
| `OPENGIRL_JOINTPUBSPLIT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_JOINTSNAP_EAGER` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_JOINTSNAP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_JOINTSNAP_ORACLE` | ? | - | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_JOINT_OVERRIDE_DIAG` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_JOURNALFIX` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_JOURNALFIX_PLACEBO` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_JSSBO_CD` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_JSSBO_CD_COUNT` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_JSSBO_CD_NEG` | ? | 0 | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_JSSBO_CD_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_KEPTSET_NEGCTL` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_KEPTSET_UNION` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_KEPT_TOUCH_EVERY` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_KEPT_WARM_BATCH` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_KEPT_WARM_BATCH_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_KEPT_WARM_BATCH_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_KHR_XFORM_OFF` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_KTMEMO` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_KTMEMO_NEGCTL` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_KTSPLIT` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_L2R2` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_L2R2_LANES` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_L2R2_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_L2R2_PAL` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_L2R2_SHARDS` | value | built in | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_L2R2_SPIN` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_L2R3_INVNEG` | opt-in | off (set 1 to turn on) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_L2R3_MIRNEG` | opt-in | off (set 1 to turn on) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_L2R3_MIRORACLE` | value | built in | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_L2R5_GRPDIFF` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_L2R5_GRPDIFF_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_L2R5_GRPDIFF_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_L2R5_PRICE` | ? | - | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_L2R5_PRICEZ` | value | built in | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_LADDER` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_AB` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_AFTERLOAD` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_AGGRESSIVE_PX` | value | built in | viewer | `engine/mesh_cache.h` |
| `OPENGIRL_LADDER_BUDGET_FRAC` | value | built in | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_CACHE_DIR` | ? | - | viewer | `engine/ladder_pool.cpp` (+5 more) |
| `OPENGIRL_LADDER_CACHE_MB` | ? | - | viewer | `engine/ladder_pool.cpp` (+1 more) |
| `OPENGIRL_LADDER_COALESCE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_CREATE` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_CULLED_NEAR` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_CURVES` | opt-in | off (set 1 to turn on) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_CURVES_TRUSTED` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_LADDER_DORMANT` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_ENTER_FRAC` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_FARFIRST` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_FG_ASSUME` | opt-in | off (set 1 to turn on) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_FG_BUILD` | opt-in | off (set 1 to turn on) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_GPU` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_gpu.cpp` (+1 more) |
| `OPENGIRL_LADDER_GPU_BUDGET_MB` | ? | - | viewer | `engine/ladder_gpu.cpp` |
| `OPENGIRL_LADDER_GPU_NEG` | ? | - | viewer | `engine/ladder_gpu.cpp` |
| `OPENGIRL_LADDER_GPU_ONE_SLOT` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_gpu.cpp` |
| `OPENGIRL_LADDER_GPU_PAUSE_MS` | ? | - | viewer | `engine/ladder_gpu.cpp` |
| `OPENGIRL_LADDER_GPU_SLICE_MS` | ? | - | viewer | `engine/ladder_gpu.cpp` |
| `OPENGIRL_LADDER_GPU_SLOTS` | opt-in | off (set 1 to turn on) | viewer | `engine/ladder_gpu.cpp` |
| `OPENGIRL_LADDER_GPU_TRACE` | opt-in | off (set 1 to turn on) | viewer | `engine/ladder_gpu.cpp` (+1 more) |
| `OPENGIRL_LADDER_HITLOG` | ? | - | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_HOT` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_HYST` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_LANES` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_LANE_BUDGET_MB` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_LANE_DEDUP` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_LADDER_LOAD` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_LOADSPILL` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_LOADSPILL_MB` | ? | - | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_LOAD_THREADS` | ? | - | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_MEDIUM_PX` | value | built in | viewer | `engine/mesh_cache.h` |
| `OPENGIRL_LADDER_MEM_GATE_MB` | value | built in | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_OPV_BUMP` | value | built in | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_PACER` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_PACER_CPU_FORCE_K` | ? | - | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_PARK_MB` | ? | - | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_POOL_CAP` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_PRESSURE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_PRESSURE_BUILD` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_PRESSURE_DUTY` | value | built in | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_PROTECT_TRIM` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_RESIDENCY` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_SCALE` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_SEL_BYPASS` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_SEL_INC` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_SEL_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_SEL_SHADOW` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_SHED_PRESSURE` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_SPILLQ_MB` | ? | - | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_SPILL_MBPS` | ? | - | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_START_UNLOCKED` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` (+1 more) |
| `OPENGIRL_LADDER_THREADS` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_THREADS_MAX` | ? | - | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_TIER` | value | 0 | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_TIGHT_P` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_TRIM` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_TRIM_ORDER` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_USER_TIER` | value | built in | viewer | `engine/renderer_c_api.cpp` |
| `OPENGIRL_LADDER_VERIFY` | opt-in | off (set 1 to turn on) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LADDER_VISIT_BAR` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LADDER_VIS_DUTY` | value | 10 | viewer | `engine/ladder_pool.cpp` (+1 more) |
| `OPENGIRL_LADDER_VIS_NEGMS` | value | 0 | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_LAMPORD` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_LAMPPROBE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/LampProbe.hs` |
| `OPENGIRL_LANE` | value | built in | dev scripts | an internal script |
| `OPENGIRL_LAZYBAND` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_LAZYBAND_DRAIN_MS` | value | built in | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_LAZYBAND_QUEUE_MB` | value | built in | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_LEDGER_NEGCTL` | opt-out | on (set 0 to turn off) | viewer | `engine/thread_ledger.cpp` |
| `OPENGIRL_LEDGER_OFFTHREAD` | opt-out | on (set 0 to turn off) | viewer | `engine/thread_ledger.cpp` |
| `OPENGIRL_LEGACY_BLEND_CULL` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LEGACY_MATERIALS` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_LEGACY_OPAQUE_PROOF` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LEGACY_SPECULAR` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LIBGCC` | script input | - | dev scripts | `tools/qc_local.ps1` |
| `OPENGIRL_LIDCOLLIDE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/LidCollide.hs` |
| `OPENGIRL_LIGHT_DIAG` | ? | - | viewer | `engine/deferred_renderer.cpp` |
| `OPENGIRL_LIGHT_SPIN` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_LINK_PBR_RESTAMP` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LIVE_SCRIPT` | ? | - | dev build only | `src/Viewer/LiveScript.hs` |
| `OPENGIRL_LLAW_FALLOFF` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` (+1 more) |
| `OPENGIRL_LLAW_PROBE` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_LOCAL_LIGHT_LAW` | ? | - | viewer | `engine/vk_engine.cpp` (+1 more) |
| `OPENGIRL_LOCAL_PROBES` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` (+2 more) |
| `OPENGIRL_LODRECON_EPS` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_LODRECON_EPS_M` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_LODRECON_EPS_MAXFRAMES` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_LODRECON_EVERY` | ? | - | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_LODRECON_FORCE_DELTA` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_LODRECON_STAGGER` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_LODRECON_THROTTLE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_LOD_APPLY_BUDGET` | ? | - | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_LOD_AREA_FLOOR` | ? | - | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_LOD_CACHE_MB` | value | built in | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_LOD_CHEAP_MEDIUM` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LOD_DEGENERATE_GUARD` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_lod_staging.cpp` |
| `OPENGIRL_LOD_FORCE_MAX` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_LOD_MAX_LEVEL` | value | built in | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_LOD_MIN_RADIUS_M` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_LOD_NEAR_HIGH_M` | value | built in | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_LOD_NOGAIN` | ? | - | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_LOD_RECONCILER` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_LOD_STAGE_BYTES_MB` | value | built in | viewer | `engine/mesh_lod_staging.cpp` |
| `OPENGIRL_LOD_SWAP_BUDGET` | ? | - | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_LOD_SWAP_COOLDOWN` | value | built in | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_LOD_W1` | ? | - | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_LOD_WITNESS` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_LOD_WORLD_DIST` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_LOGIN_PROFILE` | ? | - | viewer | `app/ImportSelftest.hs` (+2 more) |
| `OPENGIRL_LOGQ` | opt-out | on (set 0 to turn off) | viewer | `app/LogqSelftest.hs` (+1 more) |
| `OPENGIRL_LOOPDELETE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_MAPS_AFTER_LOAD` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/AssetCollect.hs` |
| `OPENGIRL_MAP_SEEN_ONLY` | opt-out | on (set 0 to turn off) | viewer | `engine/collect_accum.cpp` |
| `OPENGIRL_MAP_SHARP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MapSharp.hs` |
| `OPENGIRL_MARKER_ANCHOR_UUIDS` | ? | - | dev build only | `src/Viewer/MarkerSchedule.hs` |
| `OPENGIRL_MARKER_CONTROL_UUIDS` | ? | - | dev build only | `src/Viewer/MarkerSchedule.hs` |
| `OPENGIRL_MARKER_EXTRACTION_ONLY` | opt-in | off (set 1 to turn on) | dev build only | `src/Viewer/MarkerSchedule.hs` (+1 more) |
| `OPENGIRL_MARKER_MIN_OSCILLATING_THRESHOLD` | value | 100 | dev build only | `src/Viewer/MarkerSchedule.hs` |
| `OPENGIRL_MARKER_OUTPUT_DIR` | ? | - | dev build only | `src/Viewer/MarkerSchedule.hs` |
| `OPENGIRL_MARKER_SUBSAMPLE_K` | value | 100 | dev build only | `src/Viewer/MarkerSchedule.hs` |
| `OPENGIRL_MARSHAL_INCR` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_MARSHAL_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_MATKEY_FIX` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_MATREUSE_INVBIND` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_MATREUSE_JOINTGATHER` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_MAT_CACHE_CAP` | value | built in | viewer | `src/Viewer/MaterialCache.hs` |
| `OPENGIRL_MAT_MAPHOLD` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_MAT_MAPS_CENSUS` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_MEMSTORM_SENTINEL` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_MEMSTORM_TRIP_MB` | value | built in | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_MESHCREATE_WITNESS_MS` | value | 20.0 | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_MESHDRAIN_BUDGET_MS` | value | built in | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_MESHEVICT_TOUCH_GATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_MESHPUMP_EARLYOUT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_MESHPUMP_RELOCATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_MESHPUMP_RELOCATE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_MESHPUMP_RELOCATE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_MESHSNAP` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_MESHSNAP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_MESHSNAP_NEGCTL_AFTER` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_MESHSNAP_SHADOW` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_MESHSNAP_STRIDE` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_MESH_CREATE_ASYNC_DECODE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_MESH_CREATE_ASYNC_STATS` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_MESH_CREATE_BLOB_AUDIT` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_decode.cpp` (+2 more) |
| `OPENGIRL_MESH_CREATE_BLOB_SABOTAGE` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_decode.cpp` (+2 more) |
| `OPENGIRL_MESH_PARK_BUDGET_MB` | value | built in | viewer | `engine/mesh_cache.cpp` (+1 more) |
| `OPENGIRL_MESH_REDRIVE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_MESH_SEAMWELD` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decode.cpp` (+1 more) |
| `OPENGIRL_MESH_STAGE_DEPTH` | value | built in | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_MESH_STAGING_POOL_MB` | ? | 256 | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_MESH_STAGING_ZERO_COPY` | ? | - | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_MIP_DEBUG` | opt-in | off (set 1 to turn on) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_MOD31_WALK_SHARD` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_MOON_DIRECT_CONTROL` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NAMETAG_FAST` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/NameTagFast.hs` |
| `OPENGIRL_NAMETAG_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/NameTagFast.hs` |
| `OPENGIRL_NAMETAG_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/NameTagFast.hs` |
| `OPENGIRL_NANHUNT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` (+1 more) |
| `OPENGIRL_NANHUNT_GUARD` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+3 more) |
| `OPENGIRL_NANHUNT_NEGCTL` | value | built in | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_NANHUNT_NEGCTL_ANGVEL` | value | built in | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_NANHUNT_NEGCTL_FIRST` | value | built in | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_NEARBYFP_ORACLE` | ? | - | viewer | `src/Viewer/SceneResolve.hs` |
| `OPENGIRL_NEARBYFP_ORACLE_DUMP` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneResolve.hs` |
| `OPENGIRL_NEARBYFP_ORACLE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneResolve.hs` |
| `OPENGIRL_NEARBYFP_ORACLE_NEGCTL_VAL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneResolve.hs` |
| `OPENGIRL_NEARBYFP_V2` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneResolve.hs` |
| `OPENGIRL_NEARBY_CHILD_INDEX` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_NEARBY_CHILD_INDEX_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_NEARBY_MISS` | ? | 0 | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_NETCAPTURE_PATH` | value | - | dev build only | `app/ImportSelftest.hs` (+9 more) |
| `OPENGIRL_NETCAP_PRIVACY` | ? | - | viewer | `app/NetCapPrivacySelftest.hs` (+2 more) |
| `OPENGIRL_NEVERBLOCK` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_NEVERBLOCK_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_NM2_DIAG_AVU` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_NM2_DIAG_EVERY` | ? | 300 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_NONINTERACTIVE` | opt-in | off (set 1 to turn on) | viewer | `app/ImportSelftest.hs` (+2 more) |
| `OPENGIRL_NOTMINE_CENSUS` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_NOTMINE_PROFGATE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_NOTMINE_TEXCULL` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_NRDRAW_SHADOW` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NRDRIFT_EVERY` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NRDRIFT_OFFTICK` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NREMIT_SPLIT` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_NRREFEED_LEAN` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NRREFEED_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NRREFEED_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NRREFEED_STALL_MS` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NR_ARM_DELTA` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NR_ARM_OVERFLOW` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NR_HITCARRY` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NR_MODE2` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NR_RESYNC_EVERY` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_NR_RESYNC_SHARD` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_OBJECT_ID_CAPTURE_DIR` | ? | - | dev build only | `engine/vk_engine.cpp` |
| `OPENGIRL_OBJ_REREQ` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_OCCLUSION_DIAG` | opt-out | on (set 0 to turn off) | viewer | `engine/occlusion.cpp` (+1 more) |
| `OPENGIRL_OCCL_COVER_PROBE` | ? | - | viewer | `engine/occlusion.cpp` |
| `OPENGIRL_OCCL_DRAINSPIKE` | opt-in | off (set 1 to turn on) | viewer | `engine/occlusion.cpp` |
| `OPENGIRL_OCCL_GRID_GUARD` | opt-out | on (set 0 to turn off) | viewer | `engine/occlusion.cpp` |
| `OPENGIRL_OCCL_NUMBERING` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decode.cpp` |
| `OPENGIRL_OCCL_STAGED_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/occlusion.cpp` |
| `OPENGIRL_OCCL_STAGED_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/occlusion.cpp` |
| `OPENGIRL_OFFTHREAD_TEXCONV` | ? | - | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_OOD_REBUILD` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_OPENAI_API_KEY` | ? | - | tests / selftests | `test/Gate/Main.hs` |
| `OPENGIRL_OQWIT` | opt-out | on (set 0 to turn off) | viewer | `engine/gpu_forensics.cpp` |
| `OPENGIRL_OQWIT_PLANT` | value | unset (off); a frame number, diagnostics only | viewer | `engine/gpu_forensics.cpp` |
| `OPENGIRL_ORACLE_CHORD` | opt-out | on (set 0 to turn off) | dev build only | `app/ImportSelftest.hs` (+1 more) |
| `OPENGIRL_ORBIT_FOLLOW` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_ORPHAN_PARENT_REQ` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_OU_SHORTTAIL` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_OVOID_DIAG` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_OVR_FACTORS` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_OVR_FALLTHROUGH` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_P0_DISPATCH` | opt-in | off (set 1 to turn on) | viewer | `engine/p0_probe.cpp` |
| `OPENGIRL_P2T_NR_TEXTURE_DEDUPE` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_PALDIRTY` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_PALDIRTY_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_PALDUMP_IDS` | ? | - | dev build only | `engine/scene_graph.cpp` |
| `OPENGIRL_PALDUMP_OUT` | ? | - | dev build only | `engine/scene_graph.cpp` |
| `OPENGIRL_PALFEED_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_PALFRAME_CHUNK` | opt-out | on (set 0 to turn off) | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALFRAME_CHUNK_ROWS` | value | built in | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALFRAME_REJECT_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALFUSE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PALFUSE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PALGATHER_CPP` | opt-out | on (set 0 to turn off) | viewer | `engine/s2g_prod.cpp` (+2 more) |
| `OPENGIRL_PALGATHER_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` (+1 more) |
| `OPENGIRL_PALPREP_AGEFREE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PALPREP_FUSE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PALPREP_FUSE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PALPREP_FUSE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PALPREP_WORKER` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PALPREP_WORKER_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PALPUSH` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/PalettePush.hs` (+1 more) |
| `OPENGIRL_PALPUSH_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PalettePush.hs` (+1 more) |
| `OPENGIRL_PALPUSH_ORACLE_EVERY` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PalettePush.hs` (+1 more) |
| `OPENGIRL_PALREHOME_FASTPATH` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_PALREHOME_QUIESCE` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_PALREHOME_TAB` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_PALREHOME_TAB_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_PALREHOME_UPLOAD_TRIGGER` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_PALREHOME_VERIFY` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_PALRHSPLIT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_PALROOTS` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_PALROOTS_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_PALSKIN` | opt-out | on (set 0 to turn off) | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALSKIN_HOLD` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_PALSKIN_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALSKIN_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_PALSKIN_ORACLE_EVERY` | value | built in | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALSOLVE2` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/AnimUnitShadow.hs` |
| `OPENGIRL_PALSOLVE2_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/AnimUnitShadow.hs` |
| `OPENGIRL_PALSOLVE2_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/AnimUnitShadow.hs` |
| `OPENGIRL_PALSOLVE_C3` | opt-out | on (set 0 to turn off) | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALSOLVE_C3_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALSOLVE_C3_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALSOLVE_C3_ORACLE_EVERY` | ? | 240 | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALSOLVE_MT` | opt-out | on (set 0 to turn off) | viewer | `engine/anim_solve.cpp` (+1 more) |
| `OPENGIRL_PALSOLVE_MT_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALSOLVE_MT_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/anim_solve.cpp` (+1 more) |
| `OPENGIRL_PALSOLVE_MT_ORACLE_EVERY` | ? | 240 | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PALSOLVE_THREADS` | ? | - | viewer | `engine/anim_solve.cpp` |
| `OPENGIRL_PAL_BREAKDOWN` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_PAL_FASTPATH` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_PAL_MICROTIMER` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_PAL_SPARSE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` (+1 more) |
| `OPENGIRL_PAL_SPARSE_PUSH` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` (+1 more) |
| `OPENGIRL_PARENT_GEN_KEY` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PARENT_INDEX` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PARENT_INDEX_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PARREC_PER_WORKER` | value | built in | dev build only | `engine/vk_engine.cpp` |
| `OPENGIRL_PARTICLE_SLIM` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/ParticleFrame.hs` |
| `OPENGIRL_PART_SHELTER` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_PBR` | opt-out | on (set 0 to turn off) | viewer | `engine/collect_accum.cpp` (+2 more) |
| `OPENGIRL_PBR_BOUNDARY_A` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_PBR_CLEARCOAT_FASTPATH` | ? | - | viewer | `engine/reflection_selector_specialization.h` |
| `OPENGIRL_PBR_CULL` | opt-in | off (set 1 to turn on) | viewer | `engine/tests/pbr_material_core_selftest.cpp` (+1 more) |
| `OPENGIRL_PBR_PROBE_FASTPATH` | ? | - | viewer | `engine/reflection_selector_specialization.h` |
| `OPENGIRL_PERF_CADENCE` | value | built in | viewer | `src/Viewer/Frame/PerfTrace.hs` |
| `OPENGIRL_PERF_LOG` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` (+7 more) |
| `OPENGIRL_PERF_LOG_GATE` | ? | - | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_PERF_LOG_PATH` | value | a new perf_* file in the checkout's top folder | viewer | `src/Viewer/Frame/PerfTrace.hs` (+1 more) |
| `OPENGIRL_PET_ANIMPOS` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/PaletteEngine.hs` |
| `OPENGIRL_PET_ROOT_LIVE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_PGEN_ORACLE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PHASELEAF` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/PhaseLeaf.hs` |
| `OPENGIRL_PHASE_STAGGER` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/OraclePhase.hs` |
| `OPENGIRL_PIDMINT_ISOLATE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PIXEL_GPU` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_gpu.cpp` (+1 more) |
| `OPENGIRL_PLYWOOD_DRAW` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_POOLSIZE_FORCE_CAPS` | ? | - | viewer | `engine/job_system.cpp` |
| `OPENGIRL_POOLSIZE_FORCE_HW` | ? | - | dev build only | `engine/job_system.cpp` |
| `OPENGIRL_POOLSIZE_NEGCTL` | ? | 0 | viewer | `engine/job_system.cpp` |
| `OPENGIRL_POOLSIZE_SIMULATE` | ? | - | viewer | `engine/job_system.cpp` |
| `OPENGIRL_POOL_SIZING` | ? | - | viewer | `engine/job_system.cpp` |
| `OPENGIRL_POPIN_B2` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_POPIN_MINE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_POPIN_REENTRY` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_PPFORCE_NOWALK` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_PRELEG_BUSY` | opt-out | on (set 0 to turn off) | dev scripts | `tools/agent_leg_launch.ps1` |
| `OPENGIRL_PRESENT_MODE` | ? | - | viewer | `engine/swapchain.cpp` |
| `OPENGIRL_PRIMSKIP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PRIMSKIP_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_PRIM_TANGENTS` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Volume.hs` |
| `OPENGIRL_PRIM_UV_SCALE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Volume.hs` |
| `OPENGIRL_PRIOLAPSE_LAZY` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_PROBE_DETAIL` | value | built in | tests / selftests | `engine/tests/avatar_fidelity_probe.cpp` |
| `OPENGIRL_PROBE_LIDS` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_PROBE_POS` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_PROJFIX` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_PROMOTE_AVATAR` | ? | - | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_PROMOTE_BACKLOG` | ? | - | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_PROMOTE_PF_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_PROTECT_MARGIN` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_PROTECT_MARGIN_CAP` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_PROTECT_SHARD` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_PROTECT_UNION` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/ProtectStage.hs` |
| `OPENGIRL_PROTECT_UNION_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/ProtectStage.hs` |
| `OPENGIRL_PROTECT_UNION_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/ProtectStage.hs` |
| `OPENGIRL_PROV_CACHE_FILES` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_PROV_CACHE_GB` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_PUMP_PROFILE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/AssetCollect.hs` (+1 more) |
| `OPENGIRL_R70_CENSUS` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_RADIUS_PROBE` | opt-in | off (set 1 to turn on) | dev build only | `src/Viewer/RadiusProbe.hs` |
| `OPENGIRL_RADIUS_PROBE_CENSUS_SEC` | value | 15.0 | viewer | `src/Viewer/RadiusProbe.hs` |
| `OPENGIRL_RADIUS_PROBE_PHASES` | ? | - | viewer | `src/Viewer/RadiusProbe.hs` |
| `OPENGIRL_RADIUS_PROBE_POP_MIN` | value | 65 | viewer | `src/Viewer/RadiusProbe.hs` |
| `OPENGIRL_RADIUS_PROBE_SEC` | value | 90.0 | viewer | `src/Viewer/RadiusProbe.hs` |
| `OPENGIRL_RADIUS_PROBE_THROTTLE_SEC` | value | 15.0 | viewer | `src/Viewer/RadiusProbe.hs` |
| `OPENGIRL_RADIUS_PROBE_WARMUP_SEC` | value | 120.0 | viewer | `src/Viewer/RadiusProbe.hs` |
| `OPENGIRL_RAWFIX_PUBLISH` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_RAWROOT_CENSUS` | ? | - | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_RDCAPTURE_FRAME` | value | -1 | dev build only | `engine/vk_engine.cpp` |
| `OPENGIRL_RDCAPTURE_GBUF_FRAME` | value | 0 | dev build only | `engine/vk_engine.cpp` |
| `OPENGIRL_RDCAPTURE_NFRAMES` | value | 1 | dev build only | `engine/vk_engine.cpp` |
| `OPENGIRL_RDCAPTURE_PATH` | ? | - | dev build only | `engine/vk_engine.cpp` |
| `OPENGIRL_RDCAPTURE_SEC` | value | -1.0 | dev build only | `engine/vk_engine.cpp` |
| `OPENGIRL_READYCACHE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READYCACHE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READYCLOSE_DEADEXEMPT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READYCLOSE_DEMAND` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_READYCLOSE_FAILFAN` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READYCLOSE_NEGCTL` | ? | - | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READYLANE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_READYTEX_DIAG` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READYTEX_K` | value | built in | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READYTEX_TOMB` | value | 256 | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_DEDUP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_DEDUP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_DEDUP_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_EVENT_F1` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_FIRST_SIGHT` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_READY_INCR` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_MEMOHASH` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_MEMOHASH_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_MEMOHASH_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_N` | value | built in | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_PIPE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_PIPE_SHADOW` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_SIG_GATE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_SIG_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_SIG_ORDER` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_SIG_TERMS` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_READY_SIG_V2` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_TEXPEND` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_TOMBSTONE_K` | value | 256 | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_UPLOAD_CADENCE` | value | built in | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_READY_UPLOAD_NARROW` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_RECON_GUARD` | value | 0.5 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_RECON_GUARD_MAX_REFUSE` | value | 0.5 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_RECON_TRUST_FLOOR` | value | 0.5 | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_REDRIVE_FUSE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_REDRIVE_FUSE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_REDRIVE_FUSE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_REENTRY_ATTRIB` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_REENTRY_ENTER_THRESH` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_REENTRY_WIN` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_REFEED_GEN` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_REFEED_GEN_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_REFEED_GEN_SHADOW` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_REFEED_JOURNAL` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_REFEED_JOURNAL_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_REFITPREP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/FrustSplit.hs` |
| `OPENGIRL_REFITPREP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/FrustSplit.hs` |
| `OPENGIRL_REFITPREP_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/FrustSplit.hs` |
| `OPENGIRL_REFITSCAN` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFITSCAN_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFITSCAN_ORACLE_EVERY` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFITTABLES` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFIT_ASYNC` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFIT_BATCH` | value | built in | viewer | `engine/texture_manager.cpp` (+1 more) |
| `OPENGIRL_REFIT_COOLDOWN` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFIT_DEMOTE_ASYNC` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFIT_DEMOTE_FAST_GATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_REFIT_FAIL_COOLDOWN` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFIT_FIRE` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_REFIT_PASS_MAX` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_REFIT_PASS_MIN` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_REFIT_SEVERE_VRAMP` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFIT_SNAP_AT` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_REFIT_STICKY_RELEASE` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFIT_WORKERS` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REFLECTION_READINESS` | ? | - | viewer | `app/ReflectionDemandFrame.hs` (+1 more) |
| `OPENGIRL_REPLAY_COUNTS_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/NetworkReplay.hs` |
| `OPENGIRL_REPLAY_COUNTS_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/NetworkReplay.hs` |
| `OPENGIRL_REPLAY_DISK_SAVE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REPLAY_EGRESS_DENY` | opt-in | off (set 1 to turn on) | viewer | `app/U10ReplayEgressSelftest.hs` (+1 more) |
| `OPENGIRL_REPLAY_FRAMES_PER_SEC` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_REPLAY_HIDE_WINDOW` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` (+2 more) |
| `OPENGIRL_REPLAY_LIVE_DECODE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_REPLAY_MOTION` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_REPLAY_PAUSE_AT_EOF` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_REPLAY_SPEED` | value | built in | viewer | `src/Viewer/ReplayDriver.hs` |
| `OPENGIRL_REPLAY_START_FRAME` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_REPLAY_START_PAUSED` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_REPLAY_SYNC` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_REPLAY_TPOSE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/NetworkReplay.hs` |
| `OPENGIRL_REPLAY_TP_TEARDOWN` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/NetworkReplay.hs` (+1 more) |
| `OPENGIRL_REPROMOTE_BUDGET` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_REPROMOTE_PER_FRAME` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_REQBAKED_FAIL_ONCE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_REQBAKED_MEMO` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/AssetCollect.hs` |
| `OPENGIRL_REQBAKED_MEMO_FORCE_STALE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/AssetCollect.hs` |
| `OPENGIRL_REQBAKED_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/AssetCollect.hs` |
| `OPENGIRL_REQUEST_REPUBLISH_SKIP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/AssetCollect.hs` |
| `OPENGIRL_RESIDENCY_FLOOR_M` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_RESOLVEBIND` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_RESOLVECULL_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_RESOLVERELOC` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_RESOLVERELOC_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_RESOLVERELOC_SHADOW` | ? | - | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_RESOLVESPLIT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/ResolveSplit.hs` |
| `OPENGIRL_RESOLVESPLIT_MEMO` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/ResolveSplit.hs` |
| `OPENGIRL_RESOLVE_HASHREUSE` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_resolve.cpp` |
| `OPENGIRL_RESOLVE_MEMO` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_resolve.cpp` |
| `OPENGIRL_RESOLVE_MEMO_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/scene_resolve.cpp` |
| `OPENGIRL_RESOLVE_R2_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_resolve.cpp` |
| `OPENGIRL_RESOLVE_ROWCAP` | ? | - | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_RESOLVE_XFORMFLAT` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_resolve.cpp` |
| `OPENGIRL_RESTORE_VIS` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_RESYNC_SHARD_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_RETAINED_2C` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_RETAINED_2CV2` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_RETAINED_DRAW` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_RG_HYDRATE_AUDIT` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_RHR_FLAGS` | value | built in | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_RIGCULL_AVATAR` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_RIGGED_DISTANCE_LOD` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawRecOracle.hs` (+1 more) |
| `OPENGIRL_RIGGED_DROP_LODS` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_RIGLEAN` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_RIGLEAN_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_RIGLEAN_ORACLE_EVERY` | ? | - | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_RLV_INV` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_RTSLOW_IO` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_S2G` | opt-out | on (set 0 to turn off) | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_AUTH` | opt-out | on (set 0 to turn off) | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_EPS` | value | built in | viewer | `engine/s2g_prod.cpp` (+1 more) |
| `OPENGIRL_S2G_ES3` | opt-out | on (set 0 to turn off) | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_ES3_ECHO_SHADOW` | opt-out | on (set 0 to turn off) | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_ES3_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_MEMCPY` | opt-out | on (set 0 to turn off) | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_MEMCPY_PROF` | ? | - | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_MEMCPY_SABOTAGE` | ? | - | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_MEMCPY_SHADOW` | ? | - | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_SAMPLE_EVERY` | value | built in | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_SAMPLE_N` | value | built in | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2G_SHADOW` | opt-in | off (set 1 to turn on) | viewer | `engine/s2g_shadow.cpp` |
| `OPENGIRL_S2G_TEST_MAX_FED` | value | built in | viewer | `engine/s2g_prod.cpp` |
| `OPENGIRL_S2_PARENT_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_S2_PARENT_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_S3_FP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_S3_FP_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_S4_ASSET_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_S4_ASSET_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_S4_FOLDS` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` (+2 more) |
| `OPENGIRL_S5_HYDRATE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_S5_HYDRATE_VERIFY` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_S5_PEEK_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_S5_PEEK_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SAFEFILE` | opt-out | on (set 0 to turn off) | viewer | `app/SafeFileSelftest.hs` (+1 more) |
| `OPENGIRL_SCENE_CULL` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCENE_CULL_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCENE_DBUF` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCENE_GAIN_JOURNAL` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCENE_GEN` | ? | - | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCENE_GEN_C1` | ? | - | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCENE_GEN_C1_NEGCTL` | ? | - | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCENE_GEN_C3` | ? | - | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCENE_GEN_C3_NEGCTL` | ? | - | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCENE_GEN_NEGCTL` | ? | - | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCENE_GEN_NEGCTL_AT` | value | built in | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCENE_GEN_ORACLE` | ? | - | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCENE_GEN_XFORM` | ? | - | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCENE_PROFILE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_SCENE_PROFILE_OLDPATH` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCENE_RESOLVE_CPP` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCENE_RESOLVE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCOUT` | opt-in | off (set 1 to turn on) | viewer | `app/ImportSelftest.hs` (+3 more) |
| `OPENGIRL_SCOUT_FORCE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCOUT_ITEM_MS` | value | 60 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_MAXQ` | value | 2000 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_NAMES` | ? | - | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_NAME_MS` | value | 300 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_NOEXIT` | ? | - | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_OUT` | ? | - | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_RADIUS` | value | 96 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_SETTLE` | value | 25 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_SWEEP_MS` | value | 200 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_TILEH` | value | 8 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_TILEW` | value | 32 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_WARMUP` | value | 20 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_X` | value | 1000 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCOUT_Y` | value | 1000 | viewer | `src/Viewer/Scout.hs` |
| `OPENGIRL_SCREENSHOT_TOUR_JSON` | ? | - | viewer | `src/Viewer/Frame/ViewerStateInit.hs` |
| `OPENGIRL_SCREENSHOT_TOUR_OUT` | ? | - | viewer | `src/Viewer/Frame/ViewerStateInit.hs` |
| `OPENGIRL_SCSNAP` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCSNAP_FORCEFRESH` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCSNAP_FORCEFRESH_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCSNAP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCSNAP_ORACLE` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SCSNAP_PAR_ORACLE` | value | built in | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCSNAP_THREADS` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SCULPTCOST` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SculptCache.hs` |
| `OPENGIRL_SDBW_HUD` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_resolve.cpp` (+1 more) |
| `OPENGIRL_SEATFIX` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SEAT_ATTACH_FIX` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_SEAT_KEEP` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SELFANIM_PLAY` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SELFBAKE_PIN` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_SELFBOM` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SELFCHECK` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/SelfCheck.hs` |
| `OPENGIRL_SELFCHECK_SEC` | value | built in | viewer | `src/Viewer/Frame/SelfCheck.hs` |
| `OPENGIRL_SELFCLOSURE_BFS` | opt-out | on (set 0 to turn off) | viewer | `engine/evict_stage.cpp` |
| `OPENGIRL_SELFCLOSURE_NEGCTL` | opt-out | on (set 0 to turn off) | viewer | `engine/evict_stage.cpp` |
| `OPENGIRL_SELFCLOSURE_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `engine/evict_stage.cpp` |
| `OPENGIRL_SELFMOTION_LOG` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SELFNET_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_SELFTEX_ANYCARD` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_SELFTEX_RECOVER` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_SELFTEX_RECOVER_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_SELF_BLOCK_ZERO` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SELF_HOLEFILL` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/SelfHoleFill.hs` |
| `OPENGIRL_SEMAX` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/SeMax.hs` |
| `OPENGIRL_SESSION_DEATH` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SessionDeath.hs` |
| `OPENGIRL_SHADOW_AMBIENT` | value | built in | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SHADOW_DERIVE_GATE` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SHADOW_FEED_A1` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_SHADOW_HYST` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SHADOW_HYST_ABS` | value | built in | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SHADOW_HYST_NEGCTL` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SHADOW_HYST_PINGPONG` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SHADOW_HYST_REL_PM` | value | built in | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SHADOW_RES` | value | built in | viewer | `engine/shadow_system.cpp` |
| `OPENGIRL_SHADOW_VP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SHADOW_VP_ORDER` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SHUTDOWN_NARRATE` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SIGHTED_DIST` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SIMPLIFY_VERIFY` | opt-in | off (set 1 to turn on) | viewer | `engine/mesh_simplify.cpp` |
| `OPENGIRL_SINGLEMODE_UNIFORMITY` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SINGLE_HIDDEN_GATE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKA2CLOCK` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKADD_DESCBATCH` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKADD_DESC_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKADD_DESC_ORACLE_EVERY` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKADD_SIGCACHE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKADD_SIG_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKADD_SIG_ORACLE_EVERY` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKADD_SPLIT_UNITS` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_FOLDCUT` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_FOLD_MEMO` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_FOLD_MEMO_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_FOLD_MEMO_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_G1` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_GATE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_P0` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_TOUCH_EVERY` | ? | 4 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_TOUCH_HIWATER` | value | 0.90 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_W1A` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_W2` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKDIRTY_WARMUP` | value | 16 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKFILL_SPLIT` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKGATE_LATCH` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKGUARD_C1DEFER` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKGUARD_DEFER` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKGUARD_PARTWIT` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKHYDBATCH` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKHYDPOOL` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKHYD_NEGCTL` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKHYD_ORACLE_EVERY` | value | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKHYD_PINGPONG` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKINADD_GUARD` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKINBUILD_MT` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKINMAT` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKINMODE` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKINOWN_DIAG` | ? | 0 | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_SKINOWN_FLIP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_SKINOWN_SHADOW` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_SKINPOKE_BATCH` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SKINPOKE_BATCH_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SKINPOKE_BATCH_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SKINSELF` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKIN_COMBINED` | opt-out | on (set 0 to turn off) | viewer | `engine/skin_combined.h` |
| `OPENGIRL_SKIN_COMBINED_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/skin_combined.cpp` (+1 more) |
| `OPENGIRL_SKIN_COMBINED_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/skin_combined.h` |
| `OPENGIRL_SKIN_COMBINED_PLAN_REUSE` | opt-out | on (set 0 to turn off) | viewer | `engine/skin_combined.h` |
| `OPENGIRL_SKIN_DEFORCE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/SkinWorkerPool.hs` |
| `OPENGIRL_SKIN_DEFORCE_CANARY` | value | built in | viewer | `src/Viewer/Skinning/SkinWorkerPool.hs` |
| `OPENGIRL_SKIN_DIST_MEMO` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Skinning/SkinWorkerPool.hs` |
| `OPENGIRL_SKIN_FORCE1MAT` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKIN_IDENTITY_MEMO` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKIN_OFFLOAD` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SKIN_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SKIN_POS16` | opt-in | off (set 1 to turn on) | viewer | `engine/skin_pos16.h` (+1 more) |
| `OPENGIRL_SKIN_POS16_PIXEL_PROBE` | opt-in | off (set 1 to turn on) | viewer | `engine/skin_pos16.h` |
| `OPENGIRL_SKIN_VQ` | opt-out | on (set 0 to turn off) | viewer | `engine/skin_vertex_gpu.h` |
| `OPENGIRL_SKIN_VQ_PROBE` | opt-in | off (set 1 to turn on) | viewer | `engine/skin_vertex_gpu.h` |
| `OPENGIRL_SKIN_VQ_PROBE_DIR` | ? | - | viewer | `engine/skin_vq_probe.inl` |
| `OPENGIRL_SKIN_VQ_PROBE_EVERY` | opt-in | off (set 1 to turn on) | viewer | `engine/skin_vq_probe.inl` |
| `OPENGIRL_SKIN_VQ_PROBE_FROM` | opt-in | off (set 1 to turn on) | viewer | `engine/skin_vq_probe.inl` |
| `OPENGIRL_SKIN_VQ_PROBE_MAX` | ? | - | viewer | `engine/skin_vq_probe.inl` |
| `OPENGIRL_SKIN_VQ_PROBE_SAVE` | opt-in | off (set 1 to turn on) | viewer | `engine/skin_vq_probe.inl` |
| `OPENGIRL_SKIN_VQ_PROBE_VOID_AT` | opt-in | off (set 1 to turn on) | viewer | `engine/skin_vq_probe.inl` |
| `OPENGIRL_SKLASTKEY` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKLASTKEY_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKLASTKEY_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKMERGE` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKMERGE_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKMERGE_XMAT` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKMERGE_XMAT_FORCE_FLOOR` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKMERGE_XMAT_NEGCTL` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKREC` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKREC_NEGCTL` | value | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKREC_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKSHARD` | ? | 1 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKSHARD_CHUNKMIN` | value | 256 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKSHARD_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKSHARD_ORDCHECK_EVERY` | value | 97 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKSHARD_PINGPONG` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKSORT_INCR` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKSORT_INCR_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKSORT_INCR_NEGSLOT` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SKSUBLIST_MAXRATIO` | value | 25 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKSUBLIST_NEGCTL_DELETE` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKSUBLIST_NEGCTL_STALE_MESH` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKSUBLIST_ORACLE_EVERY` | value | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SKSUBLIST_STABLE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_SK_MAT_EVENT_SYNC` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SK_NUMCUT` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SK_NUMCUT_L5` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SK_OBSERVER_RO` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SK_TRANSFORM_MEMO` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SK_TRANSFORM_MEMO_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SLIMSPINE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SlimSpine.hs` |
| `OPENGIRL_SLIM_CONSUMERS` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SlimSpine.hs` |
| `OPENGIRL_SLIM_OBJECTS` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SlimSpine.hs` |
| `OPENGIRL_SL_GROUND` | opt-out | on (set 0 to turn off) | viewer | `engine/terrain_system.cpp` |
| `OPENGIRL_SL_MB6` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SL_MB6NEG` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SL_MB6ORC` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SL_TSPLIT` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SMALLFILE_ASYNC` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SmallFileWriter.hs` (+1 more) |
| `OPENGIRL_SNAPFRESH_DIAG` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SNAPFRESH_NEGCTL` | ? | 0 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SNAPSLIM` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SNAPSLIM_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SNAPSPLIT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/SnapSplit.hs` |
| `OPENGIRL_SNAP_CAM_EPS` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SNAP_CONTENT_TOL` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SNAP_IBCOPY` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SNAP_JMCOPY` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SNAP_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SNAP_PARTIAL_MAX` | value | 3 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SNAP_PARTIAL_REFILL` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SNAP_PATCH` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SNAP_PATCH_HUDFIX` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SNAP_PATCH_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SNAP_REPLACE_STRUCT` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_object_manager.cpp` |
| `OPENGIRL_SNAP_REUSE` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SNAP_SPLIT` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SNAP_STALE_FRAMES` | value | 3 | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SOFTALPHA_MONOTONE` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_SOFT_ALPHA` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SOUND_DISPATCH` | ? | - | viewer | `src/Audio/SoundCache.hs` |
| `OPENGIRL_SPIKE_DUMP_MS` | ? | - | viewer | `src/Viewer/Frame/PerfTrace.hs` |
| `OPENGIRL_SPINNER_WORKER` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SPINNER_WORKER_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SPLASH` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Splash.hs` |
| `OPENGIRL_SRC10D` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_SRC10D_MECHTEST` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SRC10D_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SRC10D_PROVENANCE` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SSBO_DEVICE_LOCAL` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_SSB_CHG` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SSB_MEMO` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_STAGING_DEFER` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_STAGING_POOL` | opt-out | on (set 0 to turn off) | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_STAMP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/Stamp.hs` |
| `OPENGIRL_STAMP_KEPT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/Stamp.hs` |
| `OPENGIRL_STAMP_NEGCTL` | value | built in | viewer | `src/Viewer/Frame/Stamp.hs` |
| `OPENGIRL_STAMP_NEGCTL_UNION` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_STAMP_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/Stamp.hs` |
| `OPENGIRL_STARTUP_PUMP` | ? | - | viewer | `app/StartupPump.hs` |
| `OPENGIRL_STATIC_AB` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_STATIC_CENSUS` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_STATIC_CERTV_DROPASK` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_STATIC_CERTV_OUT` | ? | - | dev build only | `engine/draw_builder.cpp` |
| `OPENGIRL_STATIC_FACE_EQ` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_STATIC_LADDER` | opt-out | on (set 0 to turn off) | viewer | `engine/ladder_pool.cpp` |
| `OPENGIRL_STATIC_LINK_PBR` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_STATIC_MOVEFIX` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_graph.cpp` |
| `OPENGIRL_STATIC_MVFAST` | opt-out | on (set 0 to turn off) | viewer | `engine/scene_graph.cpp` |
| `OPENGIRL_STATIC_NEGCTL_COARSEST` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_STATIC_NEGCTL_MX` | opt-in | off (set 1 to turn on) | viewer | `engine/draw_builder.cpp` |
| `OPENGIRL_SUBMITLAT` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_SUITE_CELL` | value | 9,19 | Suite / dev scripts | `suite/tools/open_claude_code.ps1` |
| `OPENGIRL_SUN_LIMIT` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_SWAP_IMAGES` | value | built in | viewer | `engine/swapchain.cpp` |
| `OPENGIRL_SYNTH_LOD` | ? | - | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_SYNTH_LOD_CELL_FRAC` | ? | - | viewer | `src/Viewer/MeshCache.hs` |
| `OPENGIRL_SYSTEM_BAKE_SUPPRESS` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_T1SKIP` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/EvictTier.hs` |
| `OPENGIRL_T1SKIP_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/EvictTier.hs` |
| `OPENGIRL_TAM_ADMIT` | opt-out | on (set 0 to turn off) | viewer | `engine/tam_admit.cpp` |
| `OPENGIRL_TAM_BC7` | opt-out | on (set 0 to turn off) | viewer | `engine/tam_bc7_cache.cpp` |
| `OPENGIRL_TAM_BC7_CAP_MB` | ? | - | viewer | `engine/tam_bc7_cache.cpp` |
| `OPENGIRL_TAM_BC7_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `engine/tam_bc7_cache.cpp` |
| `OPENGIRL_TAM_BC7_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `engine/tam_bc7_cache.cpp` |
| `OPENGIRL_TAM_CENSUS` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_TAM_HEADROOM` | value | built in | viewer | `engine/tam_admit.cpp` |
| `OPENGIRL_TAM_SELFTEST_DRAIN_CLOCK_LATE_MS` | value | built in | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_TAM_SELFTEST_IGNORE_ABANDON` | opt-in | off (set 1 to turn on) | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_TAM_SELFTEST_NO_INIT_START` | opt-in | off (set 1 to turn on) | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_TAM_SELFTEST_NO_SEED_POLL` | opt-in | off (set 1 to turn on) | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_TAM_SELFTEST_SEED_STALL_MS` | value | built in | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_TAM_SELFTEST_SKIP_CLOSE_ON_ABANDON` | opt-in | off (set 1 to turn on) | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_TAM_SELFTEST_STALL_IN_WRITE_MS` | value | built in | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_TAM_SELFTEST_STALL_MS` | value | 0 | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_TAM_SELFTEST_TMP_SWEEP_ALL` | opt-in | off (set 1 to turn on) | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_TAM_SHUTDOWN_ABANDON` | opt-out | on (set 0 to turn off) | viewer | `engine/tam_bc7_cache.cpp` (+1 more) |
| `OPENGIRL_TAM_TMP_SWEEP` | opt-out | on (set 0 to turn off) | viewer | `engine/tam_bc7_cache.cpp` |
| `OPENGIRL_TANGENT_GREEN_UP` | opt-out | on (set 0 to turn off) | viewer | `engine/mesh_decode.cpp` (+1 more) |
| `OPENGIRL_TELPHASE` | opt-out | on (set 0 to turn off) | viewer | `engine/tel_phase.h` (+1 more) |
| `OPENGIRL_TERMDUMP` | ? | - | viewer | `engine/hang_watchdog.cpp` (+1 more) |
| `OPENGIRL_TERMDUMP_PLANT` | value | 0 | dev build only | `engine/renderer_api.cpp` |
| `OPENGIRL_TERSE_BATCH` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_TERSE_BATCH_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_TERSE_TE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_TERSE_TE_DIAG` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_TEXANIM_DUMP_AT` | value | built in | viewer | `engine/texanim_runtime.h` |
| `OPENGIRL_TEXANIM_LEGACY_MAPS` | ? | - | viewer | `engine/texanim_runtime.h` |
| `OPENGIRL_TEXANIM_LEN0` | ? | - | viewer | `engine/texanim_runtime.h` |
| `OPENGIRL_TEXDUMP_ALLUV` | ? | - | dev build only | `engine/draw_builder.cpp` |
| `OPENGIRL_TEXDUMP_LIDS` | ? | - | dev build only | `engine/draw_builder.cpp` |
| `OPENGIRL_TEXDUMP_OUT` | ? | - | dev build only | `engine/draw_builder.cpp` |
| `OPENGIRL_TEXFB_FLOOR_HEAP` | opt-out | on (set 0 to turn off) | viewer | `engine/vram_scale.cpp` |
| `OPENGIRL_TEXQ_CENSUS` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_TEXQ_MERGE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/MeshCache.hs` (+1 more) |
| `OPENGIRL_TEXREADY_REFEED` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_TEXTURE_ANIMATION` | opt-out | on (set 0 to turn off) | viewer | `engine/texanim_runtime.h` |
| `OPENGIRL_TEX_CUT` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_DOWN_MINT` | opt-in | off (set 1 to turn on) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_DROP_BOUND` | ? | - | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_EAGER_REBIND` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_EVICT_DIAG` | opt-in | off (set 1 to turn on) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_EVICT_FAST_GATE` | ? | - | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_EVICT_MIN_AGE_FRAMES` | value | built in | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_FAST_CEILING` | value | built in | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_FLOOR` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_FLOOR_STAMPED` | ? | - | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_MINT_BUDGET` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_PREFIX_KB` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_TEX_PRESSURE_TRICKLE` | value | built in | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_REFIT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_TEX_RETIRE_AT_FLOOR` | opt-out | on (set 0 to turn off) | viewer | `engine/renderer_types.h` |
| `OPENGIRL_TEX_RETIRE_GATE` | opt-out | on (set 0 to turn off) | viewer | `engine/renderer_types.h` |
| `OPENGIRL_TEX_SENSOR_TRUTH` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` (+1 more) |
| `OPENGIRL_TEX_SHARPEN` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_TEX_SHARPEN_CEIL` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_TEX_STAMP_DELTA` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_TEX_STAMP_EVERY` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_TEX_STAMP_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_TEX_STICKY_SCREEN_BOUND` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_TEX_SUBMIT_CHUNK` | value | built in | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_TEX_UPGRADE_COOLDOWN_FRAMES` | value | built in | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_UPLOAD_REDRIVE` | opt-out | on (set 0 to turn off) | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_TEX_UPLOAD_RETRY` | ? | - | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_THREAD_LEDGER` | opt-out | on (set 0 to turn off) | viewer | `engine/thread_ledger.cpp` (+1 more) |
| `OPENGIRL_THREAD_LEDGER_EVERY` | value | 600 | viewer | `engine/thread_ledger.cpp` (+1 more) |
| `OPENGIRL_TIER_DEMOTE_BUDGET` | value | built in | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_TIER_JOINFREE` | ? | - | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_TIER_PROMOTE_BUDGET` | value | built in | viewer | `engine/mesh_cache.cpp` |
| `OPENGIRL_TIER_RESERVE_MB` | value | built in | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_TINT_LINEAR` | opt-out | on (set 0 to turn off) | viewer | `engine/draw_builder.cpp` (+1 more) |
| `OPENGIRL_TOUCH_DESTACK` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_TPFAIL_BOUNDED` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TeleportHandler.hs` |
| `OPENGIRL_TPSHED_HOSTROOM` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/TpShed.hs` |
| `OPENGIRL_TP_CHEEKY` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Splash.hs` |
| `OPENGIRL_TP_IMGUI` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Splash.hs` |
| `OPENGIRL_TP_MINTIME` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Splash.hs` |
| `OPENGIRL_TP_SHED` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/TpShed.hs` |
| `OPENGIRL_TP_SPLASH_HANDOVER` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_TP_SPLASH_HANDOVER_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_TP_STOP_LEFTBEHIND` | ? | - | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_TRNFACECTR` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_TRNORDER` | ? | - | viewer | `engine/blink_catcher.cpp` (+1 more) |
| `OPENGIRL_TSHADOW_GRP` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_TSHADOW_GRP_NEGCTL` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_TXSPLIT` | opt-in | off (set 1 to turn on) | viewer | `engine/txsplit.h` |
| `OPENGIRL_TXSPLIT_PATH` | ? | - | viewer | `engine/txsplit.h` |
| `OPENGIRL_UAF_WITNESS` | opt-out | on (set 0 to turn off) | viewer | `engine/renderer_types.h` |
| `OPENGIRL_UDP_UNHANDLED_LOG` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_UI_CJK` | ? | - | viewer | `engine/overlay_system.cpp` |
| `OPENGIRL_UI_FROST_TRACE` | opt-in | off (set 1 to turn on) | viewer | `engine/ui_frost.cpp` |
| `OPENGIRL_UI_THEME` | value | 2 | viewer | `engine/overlay_system.cpp` |
| `OPENGIRL_UNDRAWN_CENSUS` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_UNSEAT_STOP_SEATANIMS` | ? | - | viewer | `src/Viewer/UdpCircuit.hs` |
| `OPENGIRL_UPDATE_BUILD_DATE` | value | built in | dev build only | `src/Viewer/BetaUpdate.hs` |
| `OPENGIRL_UPDATE_DIR` | value | built in | dev build only | `src/Viewer/BetaUpdate.hs` |
| `OPENGIRL_UPDATE_MANIFEST_URL` | value | built in | dev build only | `src/Viewer/BetaUpdate.hs` |
| `OPENGIRL_UPDATE_NOW` | value | built in | dev build only | `src/Viewer/BetaUpdate.hs` |
| `OPENGIRL_UPDATE_TEST` | opt-in | off (set 1 to turn on) | dev build only | `src/Viewer/BetaUpdate.hs` |
| `OPENGIRL_UPDATE_TEST_SIGNER` | value | built in | dev build only | `src/Viewer/BetaUpdate.hs` |
| `OPENGIRL_UPDATE_VERSION` | value | built in | dev build only | `src/Viewer/BetaUpdate.hs` |
| `OPENGIRL_UPLREJECT_GATE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_UPLREJECT_HOLD` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_VACUUM` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/AssetVacuum.hs` |
| `OPENGIRL_VACUUM_AT_FRAME` | value | built in | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_VACUUM_DIR` | value | the capture's .assets folder | viewer | `src/Viewer/ReplayAssets.hs` (+1 more) |
| `OPENGIRL_VACUUM_LANES` | ? | - | viewer | `src/Viewer/AssetVacuum.hs` |
| `OPENGIRL_VBMERGE` | opt-out | on (set 0 to turn off) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_VERDICTS_PATH` | ? | - | viewer | `app/OpenGirl.hs` |
| `OPENGIRL_VERTEX_ATLAS_MB` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_VISCORE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/VisCore.hs` |
| `OPENGIRL_VISCORE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/VisCore.hs` |
| `OPENGIRL_VISCORE_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/VisCore.hs` |
| `OPENGIRL_VISFP_TIERHOLD` | opt-out | on (set 0 to turn off) | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_VISFP_TTGEN` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_VISPHASE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/VisPhase.hs` |
| `OPENGIRL_VISUAL_CAPTURE` | ? | - | viewer | `src/Viewer/VisualCorpusR9.hs` |
| `OPENGIRL_VISUAL_CAPTURE_SHA256` | ? | - | viewer | `src/Viewer/VisualCorpusR9.hs` |
| `OPENGIRL_VISUAL_DRAW_DISTANCE` | value | built in | viewer | `src/Viewer/VisualCorpusR9.hs` |
| `OPENGIRL_VISUAL_QUALITY` | value | built in | viewer | `src/Viewer/VisualCorpusR9.hs` |
| `OPENGIRL_VISUAL_R9_DIR` | ? | - | viewer | `src/Viewer/VisualCorpusR9.hs` |
| `OPENGIRL_VISUAL_R9_LAUNCH_CENSUS` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/VisualCorpusR9.hs` |
| `OPENGIRL_VIS_HISTORY_K` | value | built in | viewer | `src/Viewer/Frame/MeshEviction.hs` |
| `OPENGIRL_VK_VALIDATION` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_VOLGEN_HASH` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_VOLGEN_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_VOLPENDING_REDISPATCH` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_VOLUMETRIC` | opt-out | on (set 0 to turn off) | viewer | `engine/volumetric_system.cpp` |
| `OPENGIRL_VOLUMETRIC_DENSITY` | value | built in | viewer | `engine/volumetric_system.cpp` |
| `OPENGIRL_VOLUMETRIC_MAX_LIGHTS` | value | built in | viewer | `engine/volumetric_system.cpp` |
| `OPENGIRL_VOLUMETRIC_NEGCTL_TEMPORAL` | opt-in | off (set 1 to turn on) | viewer | `engine/volumetric_system.cpp` |
| `OPENGIRL_VOLUMETRIC_STEPS` | value | built in | viewer | `engine/volumetric_system.cpp` |
| `OPENGIRL_VOL_GEN_BUDGET` | value | built in | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_VOL_GEN_BUDGET_MS` | value | built in | viewer | `src/Viewer/Frame/DrawLoopBody.hs` |
| `OPENGIRL_VRAMSCALE_FORCE_MB` | ? | - | viewer | `engine/vram_scale.cpp` |
| `OPENGIRL_VRAM_AUTOSCALE` | opt-out | on (set 0 to turn off) | viewer | `engine/vram_scale.cpp` |
| `OPENGIRL_VRAM_BUFFER_STEPS` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_VRAM_GRACEFUL_BUFFER` | ? | - | viewer | `engine/resource_manager.cpp` |
| `OPENGIRL_VRAM_REAL_BUDGET` | opt-out | on (set 0 to turn off) | viewer | `engine/renderer_api.cpp` |
| `OPENGIRL_VRAM_REFUSE_SHED` | ? | - | viewer | `engine/texture_manager.cpp` |
| `OPENGIRL_VRAM_RESIDENCY` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_VRAM_SETPOINT` | value | built in | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_VRAM_SHED_PCT` | value | built in | viewer | `engine/vram_governor.h` |
| `OPENGIRL_VRAM_TARGET_PCT` | value | built in | viewer | `engine/vram_governor.h` |
| `OPENGIRL_VRAM_TEX_ADAPT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/TextureCache.hs` |
| `OPENGIRL_VRAM_TEX_FLOOR_MB` | value | built in | viewer | `engine/vram_governor.h` |
| `OPENGIRL_VRAM_TRACK` | value | 0 | viewer | `engine/vk_engine.cpp` |
| `OPENGIRL_WALK_COMMAND` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` (+2 more) |
| `OPENGIRL_WALK_NONCE` | ? | - | viewer | `app/ReflectionLifecycle.hs` (+2 more) |
| `OPENGIRL_WALK_OBSERVATION` | ? | - | viewer | `app/WalkCapture.hs` |
| `OPENGIRL_WATCH_LID` | value | built in | viewer | `engine/scene_object_manager.cpp` (+1 more) |
| `OPENGIRL_WINDOWED_LOAD` | ? | - | viewer | `app/OpenGirl.hs` (+1 more) |
| `OPENGIRL_WORKER2` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_WORKER2_ORACLE` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_WORKER2_ORACLE_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_WORKER2_THREADS` | value | built in | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_WORKER_READY_INCR` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_WORKER_READY_INCR_NEGCTL` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_WORKER_READY_INCR_ORACLE` | opt-in | off (set 1 to turn on) | viewer | `src/Viewer/SceneDoubleBuffer.hs` |
| `OPENGIRL_WORLD_LOADING_PAINT` | opt-out | on (set 0 to turn off) | viewer | `src/Viewer/Splash.hs` |
| `OPENGIRL_XING2` | opt-out | on (set 0 to turn off) | viewer | `app/TpXingSelftest.hs` (+1 more) |
| `BG_SUITE_CONFIG` | value | suite_config.local.env next to the script | dev scripts | `tools/suite_config.ps1` |
| `CANCEL6C_EXACT` | value | built in | tests / selftests | an internal script |
| `CANCEL6C_GEO` | value | built in | tests / selftests | an internal script |
| `DIAG_CFG` | ? | - | tests / selftests | `engine/tests/qem_operator_probe.cpp` |
| `DIAG_VERBATIM` | opt-in | off (set 1 to turn on) | tests / selftests | `engine/tests/qem_operator_probe.cpp` |
| `DIAG_WHO` | ? | - | tests / selftests | `engine/tests/qem_operator_probe.cpp` |
| `DRAW_DIST` | value | built in | viewer | `app/OpenGirl.hs` (+2 more) |
| `ELLIE_NOPAUSE` | opt-in | off (set 1 to turn on) | launch scripts | `setup_ellie_claude.bat` (+2 more) |
| `J7_MOCK_EARLY_PUBLISH` | ? | 0 | tests / selftests | `engine/tests/material_oracle/j7_fixture_cpu_control.cpp` (+1 more) |
| `J7_SURFACE_FAULT` | ? | - | tests / selftests | `engine/tests/material_oracle/j7_surface_fixture_control.cpp` |
| `M31_PYTHON` | ? | - | tests / selftests | `test/Gate/Main.hs` |
| `O4_LAUNCH_CONFIG_B64` | script input | - | dev scripts | `tools/soak_standard.ps1` |
| `OA1_APP_TERMINAL_OUTPUT` | ? | - | viewer | `app/AppTerminal.hs` |
| `OA1_FACE_EQ_TARGET` | value | built in | viewer | `engine/draw_builder.cpp` |
| `OA1_LIFECYCLE_PUBLICATION_MUTEX` | ? | - | viewer | `app/LifecyclePublication.hs` |
| `OA1_REFLECTION_LIFECYCLE` | opt-out | on (set 0 to turn off) | viewer | `app/LifecyclePublication.hs` (+1 more) |
| `OA1_WALK_PUBLICATION_COORDINATED` | opt-in | off (set 1 to turn on) | viewer | `app/LifecyclePublication.hs` |
| `OA2_ANIMATED_IBL_DIAGNOSTICS` | ? | 999 | viewer | `engine/reflection_scene_gpu.cpp` (+1 more) |
| `OA2_GEOMETRY_COST` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OA2_REFLECTION_GAP_FILE` | ? | - | viewer | `engine/vk_engine.cpp` |
| `OA2_REFLECTION_LIFETIME_TRACE` | ? | - | viewer | `engine/reflection_lifetime_trace.h` |
| `OA2_RESIDENT_COVERAGE` | ? | - | viewer | `engine/draw_builder.cpp` |
| `OA_CONTROL_DEBUG` | script input | - | dev scripts | an internal script |
| `PIX6D_CPU` | value | built in | tests / selftests | an internal script |
| `PIX6D_NEG` | value | 1 | tests / selftests | an internal script |
| `PIXCPU6C_NEG` | value | built in | tests / selftests | an internal script |
| `QDG_NEG` | value | built in | tests / selftests | an internal script (+1 more) |
| `QDG_TIERS` | value | built in | tests / selftests | an internal script |
| `QD_FRACS` | value | built in | tests / selftests | an internal script (+4 more) |
| `QD_GUARD_ONLY` | opt-in | off (set 1 to turn on) | dev scripts | an internal script (+1 more) |
| `QD_JNDIR` | value | 1 | tests / selftests | an internal script (+4 more) |
| `QD_JODIR` | value | 1 | tests / selftests | an internal script (+5 more) |
| `QD_KBORDER` | value | built in | tests / selftests | an internal script (+1 more) |
| `QD_KSEAM` | value | built in | tests / selftests | an internal script (+1 more) |
| `QD_LAMBDAN` | value | built in | tests / selftests | an internal script (+4 more) |
| `QD_LEVER` | value | built in | tests / selftests | an internal script (+4 more) |
| `QD_POSES` | value | 1 | tests / selftests | an internal script (+2 more) |
| `QD_PXB0` | value | 1 | tests / selftests | an internal script (+5 more) |
| `QD_UVW` | value | built in | tests / selftests | an internal script (+1 more) |
| `REGION_GUARD_START_REGION` | script input | - | dev scripts | `tools/arm_driver.ps1` (+6 more) |
| `RLV_B1_NEG` | opt-in | off (set 1 to turn on) | tests / selftests | `app/RlvB1Selftest.hs` |
| `RLV_B2_NEG` | opt-in | off (set 1 to turn on) | tests / selftests | `app/RlvB2Selftest.hs` |
| `RLV_B2_TIMING_FOLDERS` | value | 500 | tests / selftests | `app/RlvB2Selftest.hs` |
| `RLV_B2_TIMING_REPS` | value | 1 | tests / selftests | `app/RlvB2Selftest.hs` |
| `S40_DISABLE_VK_TIMING` | opt-in | off (set 1 to turn on) | viewer | `engine/renderer_c_api.cpp` |
| `S40_DISABLE_VRAM_QUERY` | opt-in | off (set 1 to turn on) | viewer | `engine/vk_engine.cpp` |
| `START_LOC` | script input | - | viewer | `app/OpenGirl.hs` (+8 more) |
| `SystemDrive` | ? | - | viewer | `src/Viewer/LoginMachine.hs` |
| `TESTCAM_FP` | opt-in | off (set 1 to turn on) | viewer | `app/OpenGirl.hs` |
| `TESTCAM_PITCH` | value | built in | viewer | `app/OpenGirl.hs` |
| `TESTCAM_PRESET` | value | built in | viewer | `app/OpenGirl.hs` |
| `TESTCAM_YAW` | value | built in | viewer | `app/OpenGirl.hs` |
