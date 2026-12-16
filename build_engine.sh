#!/usr/bin/env bash
# build_engine.sh — Build engine DLL with Clang+Ninja and deploy to project root
#
# Usage:
#   ./build_engine.sh          # build only if sources changed
#   ./build_engine.sh --force  # always rebuild
#   ./build_engine.sh --copy   # skip build, just copy existing DLL
#
# Requirements (each path can be overridden by an env var; unset = the default shown):
#   - Clang:  C:/ghcup/ghc/9.12.2/mingw/bin/clang++.exe      OPENGIRL_CLANGXX
#             (must be the mingw-target clang that ships with GHC, NOT an MSVC-target clang:
#              an MSVC-ABI engine DLL is broken at runtime)
#             C compiler: the same dir's clang.exe              OPENGIRL_CLANG
#   - Ninja:  C:/tools/ninja.exe, else ninja on PATH          OPENGIRL_NINJA
#   - CMake:  on PATH
#   - Vulkan SDK: VULKAN_SDK env var set

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
source "$SCRIPT_DIR/tools/opengirl_env.sh"   # [NAME-SCRUB] pre-rename setting names still read
ENGINE_DIR="$SCRIPT_DIR/engine"
BUILD_DIR="$ENGINE_DIR/build_clang"
DLL_NAME="sl-engine-dll.dll"
DEST_ROOT="$SCRIPT_DIR/sl-engine-dll.dll"
DIST_BUILD="$SCRIPT_DIR/dist-newstyle/build/x86_64-windows/ghc-9.12.2/opengirlH-0.2.0.0/x/opengirl/build/opengirl"

# [lane-SUITE B3] Env-overridable for clones off the fleet layout; unset = exactly today's values.
CLANG="${OPENGIRL_CLANGXX:-C:/ghcup/ghc/9.12.2/mingw/bin/clang++.exe}"
case "$CLANG" in
    *++.exe) CLANG_C_DEFAULT="${CLANG%++.exe}.exe" ;;
    *++)     CLANG_C_DEFAULT="${CLANG%++}" ;;
    *)       CLANG_C_DEFAULT="C:/ghcup/ghc/9.12.2/mingw/bin/clang.exe" ;;
esac
CLANG_C="${OPENGIRL_CLANG:-$CLANG_C_DEFAULT}"
NINJA="${OPENGIRL_NINJA:-C:/tools/ninja.exe}"
if [ -z "${OPENGIRL_NINJA:-}" ] && [ ! -f "$NINJA" ] && command -v ninja &>/dev/null; then
    NINJA="$(command -v ninja)"
fi

# --- Parse args ---
FORCE=0
COPY_ONLY=0
for arg in "$@"; do
    case "$arg" in
        --force) FORCE=1 ;;
        --copy)  COPY_ONLY=1 ;;
        *)       echo "Unknown arg: $arg"; exit 1 ;;
    esac
done

# --- Shader helper [lane-SUITE, Envy 4d4cbe87] ---
# run.bat copies the ROOT shaders/*.spv beside the exe; CMake compiles them into $BUILD_DIR/shaders. A .spv is copied
# to the root ONLY when its bytes differ from the root copy (byte compare, never mtime), with one line per file
# changed, so on a box whose compiler reproduces the tracked bytes an engine build writes nothing here. Called only
# right after a real CMake build: the up-to-date and --copy paths never touch shaders/, because a byte compare cannot
# tell an old build dir from a newer tracked shader.
SHADERS_BUILT="$BUILD_DIR/shaders"
SHADERS_ROOT="$SCRIPT_DIR/shaders"

deploy_shaders() {
    if [ ! -d "$SHADERS_BUILT" ]; then
        echo "WARNING: no compiled shaders at $SHADERS_BUILT; $SHADERS_ROOT left as it is."
        return 0
    fi
    mkdir -p "$SHADERS_ROOT"
    local changed=0 total=0 f name
    for f in "$SHADERS_BUILT"/*.spv; do
        [ -e "$f" ] || continue
        total=$((total + 1))
        name="$(basename "$f")"
        if [ ! -f "$SHADERS_ROOT/$name" ] || ! cmp -s "$f" "$SHADERS_ROOT/$name"; then
            cp "$f" "$SHADERS_ROOT/$name"
            echo "Shader updated: shaders/$name"
            changed=$((changed + 1))
        fi
    done
    echo "Shaders: $changed of $total changed in $SHADERS_ROOT"
}

# --- Import lib helper [lane-SUITE B5] ---
# The viewer, the QC test-suites and most selftests link the engine IMPORT LIB from
# engine/build-oa1-channel/ (opengirlH.cabal extra-lib-dirs). remote_build_BoxName.ps1 copies its fresh one
# there under both names after every engine build; this does the same, so a locally built DLL and its
# import lib move together. CMake names it sl-engine-dll.dll.a (IMPORT_PREFIX ""); lld takes
# lib<name>.dll.a first, and that name is the tracked one. The unprefixed copy is gitignored (*.dll.a).
CHANNEL_DIR="$ENGINE_DIR/build-oa1-channel"
IMPLIB_NAME="sl-engine-dll.dll.a"

deploy_implib() {
    local src="$BUILD_DIR/$IMPLIB_NAME"
    if [ ! -f "$src" ]; then
        echo "WARNING: import lib not found at $src; $CHANNEL_DIR left as it is."
        return 0
    fi
    mkdir -p "$CHANNEL_DIR"
    cp "$src" "$CHANNEL_DIR/$IMPLIB_NAME"
    cp "$src" "$CHANNEL_DIR/lib$IMPLIB_NAME"
    echo "Copied import lib to: $CHANNEL_DIR/$IMPLIB_NAME and lib$IMPLIB_NAME"
}

# --- Copy helper ---
deploy_dll() {
    local src="$1"
    if [ ! -f "$src" ]; then
        echo "ERROR: DLL not found at $src"
        exit 1
    fi

    local size
    size=$(stat -c%s "$src" 2>/dev/null || stat -f%z "$src" 2>/dev/null || wc -c < "$src")
    echo "DLL size: $size bytes ($(( size / 1024 ))KB)"

    # Sanity: Clang builds are >1.5MB, MSVC builds are ~1.06MB
    if [ "$size" -lt 1500000 ]; then
        echo "WARNING: DLL is smaller than expected (<1.5MB). This may be an MSVC build."
        echo "         Clang builds are typically ~2MB. Proceeding anyway."
    fi

    cp "$src" "$DEST_ROOT"
    echo "Copied to: $DEST_ROOT"

    if [ -d "$DIST_BUILD" ]; then
        cp "$src" "$DIST_BUILD/sl-engine-dll.dll"
        echo "Copied to: $DIST_BUILD/sl-engine-dll.dll"
    else
        echo "Note: dist-newstyle build dir not found (run cabal build first)"
    fi
    # (The nvJPEG2000 redist DLL copy that stood here was removed 2026-10-28,
    # NVJ-DELETE: the engine no longer loads cudart64_12 / nvjpeg2k_0.)

    deploy_implib
}

# --- Copy-only mode ---
if [ "$COPY_ONLY" -eq 1 ]; then
    echo "=== Copy-only mode ==="
    deploy_dll "$BUILD_DIR/$DLL_NAME"
    exit 0
fi

# --- Check tools ---
if [ ! -f "$CLANG" ]; then
    echo "ERROR: Clang not found at $CLANG (set OPENGIRL_CLANGXX to GHC's mingw clang++.exe)"
    exit 1
fi

if [ ! -f "$NINJA" ]; then
    echo "ERROR: Ninja not found at $NINJA (set OPENGIRL_NINJA, or put ninja on PATH)"
    exit 1
fi

if ! command -v cmake &>/dev/null; then
    echo "ERROR: cmake not found on PATH"
    exit 1
fi

# --- Check if rebuild needed ---
needs_rebuild() {
    local dll="$BUILD_DIR/$DLL_NAME"

    # No DLL yet => rebuild
    [ ! -f "$dll" ] && return 0

    # Check if any engine source is newer than the DLL
    local newer
    newer=$(find "$ENGINE_DIR" -maxdepth 1 \( -name '*.cpp' -o -name '*.h' \) -newer "$dll" 2>/dev/null | head -1)
    [ -n "$newer" ] && return 0

    # Check CMakeLists.txt
    [ "$ENGINE_DIR/CMakeLists.txt" -nt "$dll" ] && return 0

    return 1
}

if [ "$FORCE" -eq 0 ] && ! needs_rebuild; then
    # [LINEAGE] Deliberate: a commit that touched no engine source does NOT force a
    # relink just to move the stamp. The stamp means "the commit whose engine sources
    # this binary WAS COMPILED FROM", which is the useful reading and stays true here;
    # churning the DLL on every unrelated commit would be worse (see CLAUDE.md on DLL
    # replacement hazards). --force re-stamps on demand.
    echo "Engine DLL is up to date. Use --force to rebuild anyway."
    # Still deploy if root copy is missing or stale
    if [ ! -f "$DEST_ROOT" ] || [ "$BUILD_DIR/$DLL_NAME" -nt "$DEST_ROOT" ]; then
        echo "Root DLL is stale or missing, deploying..."
        deploy_dll "$BUILD_DIR/$DLL_NAME"
    fi
    # [lane-SUITE B5] Same rule for the import lib: copy only when the channel copy is missing or older
    # than this build's (a freshly checked-out tracked lib is newer than an old build dir and is kept).
    if [ -f "$BUILD_DIR/$IMPLIB_NAME" ] && { [ ! -f "$CHANNEL_DIR/lib$IMPLIB_NAME" ] || [ "$BUILD_DIR/$IMPLIB_NAME" -nt "$CHANNEL_DIR/lib$IMPLIB_NAME" ]; }; then
        echo "Channel import lib is stale or missing, deploying..."
        deploy_implib
    fi
    exit 0
fi

# --- Configure (if needed) ---
echo "=== Building engine DLL with Clang + Ninja ==="

# [LINEAGE] The commit this DLL is being compiled at, printed by the engine at init
# as "[LINEAGE] engine=<sha>". Empty (no git, tarball, git not on PATH) is fine —
# CMake turns it into "unknown" and the build proceeds. Never let this fail the build.
# --short=8, not bare --short: bare --short auto-sizes with repo growth, so the engine
# and viewer halves would eventually print different-width shas for the same commit and
# stop being diffable at a glance. The Haskell BuildStamp splice pins 8 for the same reason.
GIT_SHA="$(git -C "$SCRIPT_DIR" rev-parse --short=8 HEAD 2>/dev/null || true)"
# A "-dirty" suffix when TRACKED files differ from HEAD. This project builds from
# uncommitted trees as a matter of policy (CLAUDE.md rule 1: do not commit until the
# user has tested), so an unqualified sha would misdescribe the majority of builds --
# the exact failure this stamp exists to prevent. -uno: untracked files are noise here
# (every worktree carries dozens of scratch reports) and do not affect the binary.
if [ -n "$GIT_SHA" ] && [ -n "$(git -C "$SCRIPT_DIR" status --porcelain -uno 2>/dev/null || true)" ]; then
    GIT_SHA="${GIT_SHA}-dirty"
fi
echo "--- [LINEAGE] stamping engine sha: ${GIT_SHA:-<none, will read \"unknown\">} ---"

if [ ! -f "$BUILD_DIR/build.ninja" ]; then
    echo "--- Configuring CMake ---"
    mkdir -p "$BUILD_DIR"
    cmake -S "$ENGINE_DIR" -B "$BUILD_DIR" \
        -G Ninja \
        -DCMAKE_C_COMPILER="$CLANG_C" \
        -DCMAKE_CXX_COMPILER="$CLANG" \
        -DCMAKE_MAKE_PROGRAM="$NINJA" \
        -DCMAKE_BUILD_TYPE=Release \
        -DBGH_GIT_SHA="$GIT_SHA"
else
    # [LINEAGE] Config-refresh: the sha lives in the CMake cache, so an already-configured
    # build dir would keep stamping whatever commit it was FIRST configured at. Re-running
    # configure here (a few seconds against a multi-minute build) is what stops the stamp
    # from going stale on every merge-chain rebuild. Only build_stamp.cpp carries the
    # define, so a changed sha costs one .obj + the link, not a full engine rebuild.
    # -S is mandatory even on an already-configured dir: CMake 4 takes the source
    # dir from the CWD when -S is absent instead of from the cache, so omitting it
    # fails with "does not appear to contain CMakeLists.txt" (verified 2026-08-01).
    echo "--- Refreshing CMake config ([LINEAGE] sha) ---"
    cmake -S "$ENGINE_DIR" -B "$BUILD_DIR" -DBGH_GIT_SHA="$GIT_SHA"
fi

# --- Build ---
echo "--- Building ---"
cmake --build "$BUILD_DIR" --target sl-engine-dll -- -j$(nproc 2>/dev/null || echo 4)

echo "--- Build complete ---"

# --- Deploy ---
deploy_dll "$BUILD_DIR/$DLL_NAME"
deploy_shaders

echo "=== Done ==="
