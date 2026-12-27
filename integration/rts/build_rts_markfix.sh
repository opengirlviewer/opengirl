#!/usr/bin/env bash
# build_rts_markfix.sh -- two faults of GHC 9.12.2's concurrent collector, three members of our runtime copy.
#   ghc-9.12.2-apstack-remember.patch   (Apply.cmm + NonMovingMark.c): stg_AP_STACK takes the saved stack of an interrupted
#       evaluation out of the heap without telling the marker, so objects in use are freed (access violation, shown by a program).
#   ghc-9.12.2-nonmoving-worker-fix.patch (NonMoving.c): the collector thread can sleep through the call to stop (a program that
#       ends waits for ever), and GHC issue 26186 (the free list is walked one step too far).
# Same pipeline as build_rts_hoistfix.sh and build_rts_nurseryfix.sh. Steps, each checked (a FAIL exits non-zero, nothing is written):
#   0. BASE archive (default: the last archive before this fix, see BASESHA) differs from the INSTALLED stock archive only in
#      NonMovingMark.thr_o (hoist fix) and Storage.thr_o (nursery fix)
#   1. official ghc-9.12.2-src.tar.xz -> rts/; the hoist patch, then the two patches, autocrlf off
#   2. compile each of the three files without and with the new patches (C: the hoist fix's flags; Cmm: ghc -O2 -split-sections)
#   3. CONTROL: without the new patches each one is the member it replaces (NonMovingMark.thr_o: BASE's own, with the hoist fix)
#   4. only the named functions changed, only updateRemembSetPushApStack_ is new, and stg_AP_STACK really calls it. The last one is
#      no formality: ghc 9.12 hands -optCmmP-DTHREADED_RTS to the .cmm preprocessor, but NOT -DTHREADED_RTS; with the wrong one the
#      barrier silently becomes "if (0)" (rts/include/Cmm.h) and everything still links.
#   5. OUTLIB = BASE with exactly these three members replaced
# Env: GHC_ROOT, WORK, BASELIB, OUTLIB, OUTDIR (for the three .obj).
# A clone without our history has no default BASE: pass BASELIB = the archive the first two scripts built, as a full path. Needs git, curl or a ready WORK/ghc-9.12.2-src.tar.xz.
set -euo pipefail
G=${GHC_ROOT:-/c/ghcup/ghc/9.12.2}; W=${WORK:-$(mktemp -d)}; REPO=$(cd "$(dirname "$0")/../.." && pwd); R=${RTSDIR:-$REPO/integration/rts}
BASESHA=e59deeb0f70f88c5cf9fbd683a5666b882af9e7f
OUTLIB=${OUTLIB:-$R/lib/libHSrts-1.0.2_thr.a}; OUTDIR=${OUTDIR:-$R}
OD=$G/mingw/bin/llvm-objdump.exe; NM=$G/mingw/bin/llvm-nm.exe; CC=$G/mingw/bin/clang.exe; AR=$G/mingw/bin/ar.exe; GHC=$G/bin/ghc.exe
ARCH=$(ls $G/lib/*/rts-1.0.2/libHSrts-1.0.2_thr.a | head -1); INC=$(ls -d $G/lib/*/rts-1.0.2/include | head -1)
fail() { echo "FAIL $*"; exit 1; }
sums() { (cd "$1" && md5sum * | sort -k2); }
differ() { { diff <(sums "$1") <(sums "$2") || true; } | grep '^>' | awk '{print $3}' | tr -d '*' | tr '\n' ' '; }
cd "$W"
# 0
if [ -n "${BASELIB:-}" ]; then cp "$BASELIB" base.a; else git -C "$REPO" cat-file blob $BASESHA:integration/rts/lib/libHSrts-1.0.2_thr.a > base.a; fi
rm -rf base0 stock0 && mkdir -p base0 stock0 && (cd base0 && "$AR" x ../base.a) && (cd stock0 && "$AR" x "$ARCH")
d=$(differ stock0 base0); [ "$d" = "NonMovingMark.thr_o Storage.thr_o " ] || fail "step 0: base differs from the installed stock in [$d]"
# 1
[ -f ghc-9.12.2-src.tar.xz ] || curl -sL -o ghc-9.12.2-src.tar.xz https://downloads.haskell.org/~ghc/9.12.2/ghc-9.12.2-src.tar.xz
rm -rf ghc-9.12.2 before obj && mkdir -p before obj/before obj/after
tar -xJf ghc-9.12.2-src.tar.xz ghc-9.12.2/rts; S=$W/ghc-9.12.2/rts
ap() { (cd ghc-9.12.2 && git -c core.autocrlf=false -c core.eol=lf apply -p1 "$R/$1") || fail "step 1: $1"; }
(cd ghc-9.12.2 && git init -q .); ap ghc-9.12.2-nonmoving-flags-hoist-fix.patch
cp $S/Apply.cmm $S/sm/NonMoving.c $S/sm/NonMovingMark.c before/
ap ghc-9.12.2-nonmoving-worker-fix.patch; ap ghc-9.12.2-apstack-remember.patch
# 2
cc1() { "$CC" --target=x86_64-unknown-windows-gnu -D_UCRT -DTHREADED_RTS -O2 -fno-strict-aliasing -fomit-frame-pointer -ffunction-sections \
          -fdata-sections -I "$S" -I "$S/include" -I "$S/sm" -I "$INC" -I "$G/mingw/include" -c "$1" -o "$2"; }
cm1() { "$GHC" -package-env - -v0 -c "$1" -o "$2" -O2 -split-sections -optCmmP-DTHREADED_RTS -this-unit-id rts-1.0.2 -I"$S/include" -I"$S"; }
cc1 before/NonMoving.c obj/before/NonMoving.thr_o; cc1 $S/sm/NonMoving.c obj/after/NonMoving.thr_o
cc1 before/NonMovingMark.c obj/before/NonMovingMark.thr_o; cc1 $S/sm/NonMovingMark.c obj/after/NonMovingMark.thr_o
cm1 before/Apply.cmm obj/before/Apply.thr_o; cm1 $S/Apply.cmm obj/after/Apply.thr_o
# 3 + 4
norm() { "$OD" -d --no-show-raw-insn "$1" | sed -E 's/^\s*[0-9a-f]+:\s*//; s/0x[0-9a-f]+ <([^+>]+)(\+0x[0-9a-f]+)?>/<\1>/g; s/# 0x[0-9a-f]+//; s/\(%rip\)//; s/^[0-9a-f]+ </</' | grep -v "^$\|file format\|Disassembly of"; }
names() { grep '^<.*>:$' "$1" | sort -u; }
body() { awk -v F="$2" '/^<.*>:$/{on=($0==F)} on' "$1"; }   # function by function: a new function in between must not count as a change
one() {  # member | functions that may change | functions that may be new
  norm base0/$1 > m; norm obj/before/$1 > b; norm obj/after/$1 > a
  diff -q m b > /dev/null || fail "step 3: $1 without the patches is not the member of the base archive (see $W/m, $W/b)"
  local changed added gone
  changed=$(for f in $(comm -12 <(names b) <(names a)); do cmp -s <(body b "$f") <(body a "$f") || echo "$f"; done | tr -d '<>:' | tr '
' ' ')
  added=$(comm -13 <(grep '^<.*>:$' b | sort) <(grep '^<.*>:$' a | sort) | tr -d '<>:' | tr '\n' ' '); gone=$(comm -23 <(grep '^<.*>:$' b | sort) <(grep '^<.*>:$' a | sort) | tr '\n' ' ')
  echo "$1: changed [$changed] new [$added] gone [$gone]"
  [ -n "$changed$added" ] || fail "step 4: $1 did not change"
  for f in $changed; do case " $2 " in *" $f "*) ;; *) fail "step 4: $1: unexpected change in $f";; esac; done
  [ "$added" = "$3" ] || fail "step 4: $1: new functions [$added], expected [$3]"; [ -z "$gone" ] || fail "step 4: $1: gone [$gone]"
}
one NonMoving.thr_o "nonmovingPruneFreeSegmentList nonmovingConcurrentMarkWorker nonmovingMark_" ""
one NonMovingMark.thr_o "" "updateRemembSetPushApStack_ "
one Apply.thr_o "stg_AP_STACK_info" ""
[ "$("$NM" obj/after/Apply.thr_o | grep -c "nonmoving_write_barrier_enabled\|updateRemembSetPushApStack_")" = 2 ] || fail "step 4: stg_AP_STACK doesn't call the new function (THREADED_RTS not seen by the .cmm preprocessor)"
# 5
rm -rf arm && mkdir -p arm/new && cp base.a arm/new.a && (cd obj/after && "$AR" r ../../arm/new.a Apply.thr_o NonMoving.thr_o NonMovingMark.thr_o 2>/dev/null) && (cd arm/new && "$AR" x ../new.a)
d=$(differ base0 arm/new); [ "$d" = "Apply.thr_o NonMoving.thr_o NonMovingMark.thr_o " ] || fail "step 5: the new archive differs from the base in [$d]"
[ "$("$AR" t arm/new.a | sort | uniq -d | wc -l)" = "$("$AR" t base.a | sort | uniq -d | wc -l)" ] || fail "step 5: a member is in the archive twice"
mkdir -p "$(dirname "$OUTLIB")" "$OUTDIR"; cp arm/new.a "$OUTLIB"
cp obj/after/Apply.thr_o "$OUTDIR/Apply_apstackfix.obj"; cp obj/after/NonMoving.thr_o "$OUTDIR/NonMoving_workerfix.obj"; cp obj/after/NonMovingMark.thr_o "$OUTDIR/NonMovingMark_hoistfix.obj"
echo "OK: three members, each one equal to its member without the patches; only the named functions changed; archive = base + these three"
sha256sum "$OUTLIB" "$OUTDIR/Apply_apstackfix.obj" "$OUTDIR/NonMoving_workerfix.obj" "$OUTDIR/NonMovingMark_hoistfix.obj"
