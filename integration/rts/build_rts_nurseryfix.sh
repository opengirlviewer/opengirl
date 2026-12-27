#!/usr/bin/env bash
# build_rts_nurseryfix.sh -- the heap-creep fix's RTS member (October 2026).
# build_rts_hoistfix.sh's pipeline for ONE more member: rts/sm/Storage.c with ghc-9.12.2-nursery-trim-fix.patch
# (resizeNurseriesEach frees inserted multi-block nursery groups before the stock front trim, so they stop
# pinning their megablocks).
# Provenance: BASELIB was the NonMovingMark-only archive (blob 67ca1cde, B9459216) that build_rts_hoistfix.sh writes.
# It produced Storage_nurseryfix.obj CD29C973 and lib/libHSrts-1.0.2_thr.a 4855B007, the files the viewer ships with.
# The patch's "nursery trim fix" comment marker is checked below, and its "#line 896" keeps the CHECK() line numbers
# of later functions unchanged. To re-run it on this tree, pass BASELIB = the NonMovingMark-only archive (step 0
# refuses the committed one, which now has two replaced members). __FILE__ is the absolute build path, so a re-run
# from another WORK gives an object that differs from CD29C973 in that one .rdata string and the file offsets after it
# (expected, not yet re-run).
#
# Steps, each checked (a FAIL exits non-zero and writes nothing):
#   0. BASE archive (default: this repo's integration/rts/lib copy) differs from the INSTALLED stock archive
#      ONLY in NonMovingMark.thr_o (the shipped hoist fix)
#   1. official ghc-9.12.2-src.tar.xz -> rts/; apply the patch with autocrlf off
#   2. compile PRISTINE and PATCHED Storage.c with the hoistfix flags
#   3. CONTROL: pristine disassembly == the installed archive's Storage.thr_o (flags reproduce the stock build)
#   4. patched vs pristine differ ONLY in functions holding resizeNurseriesEach's code (itself, or
#      resizeNurseriesFixed / resizeNurseries where it was inlined), and in at least one of them
#   5. OUTLIB = BASE with ONLY Storage.thr_o replaced (member-by-member md5 diff vs BASE = exactly that one)
# Env: GHC_ROOT, WORK, PATCH, BASELIB, OUTLIB, OUTOBJ (defaults below). OUTLIB may equal BASELIB (in-place).
set -euo pipefail
G=${GHC_ROOT:-/c/ghcup/ghc/9.12.2}
W=${WORK:-$(mktemp -d)}
REPO=$(cd "$(dirname "$0")/../.." && pwd)
PATCH=${PATCH:-$REPO/integration/rts/ghc-9.12.2-nursery-trim-fix.patch}
BASELIB=${BASELIB:-$REPO/integration/rts/lib/libHSrts-1.0.2_thr.a}
OUTLIB=${OUTLIB:-$REPO/integration/rts/lib/libHSrts-1.0.2_thr.a}
OUTOBJ=${OUTOBJ:-$REPO/integration/rts/Storage_nurseryfix.obj}
OD=$G/mingw/bin/llvm-objdump.exe; CC=$G/mingw/bin/clang.exe; AR=$G/mingw/bin/ar.exe
ARCH=$(ls $G/lib/*/rts-1.0.2/libHSrts-1.0.2_thr.a | head -1)
INC=$(ls -d $G/lib/*/rts-1.0.2/include | head -1)
cd "$W"
rm -rf base0 stock0 && mkdir -p base0 stock0
cp "$BASELIB" base.a
(cd base0 && "$AR" x ../base.a) && (cd stock0 && "$AR" x "$ARCH")
d0=$({ diff <(cd stock0 && md5sum * | sort -k2) <(cd base0 && md5sum * | sort -k2) || true; } | grep '^>' | awk '{print $3}' | tr -d '*' | tr '\n' ' ')
[ "$d0" = "NonMovingMark.thr_o " ] || { echo "FAIL step 0: base differs from installed stock in [$d0], expected [NonMovingMark.thr_o ]"; exit 1; }
[ -f ghc-9.12.2-src.tar.xz ] || curl -sL -o ghc-9.12.2-src.tar.xz https://downloads.haskell.org/~ghc/9.12.2/ghc-9.12.2-src.tar.xz
rm -rf ghc-9.12.2 pristine out_pristine out_patched stockm && mkdir -p pristine out_pristine out_patched stockm
tar -xJf ghc-9.12.2-src.tar.xz ghc-9.12.2/rts
cp ghc-9.12.2/rts/sm/Storage.c pristine/Storage.c
(cd ghc-9.12.2 && git init -q . && git -c core.autocrlf=false -c core.eol=lf apply -p1 "$PATCH")
grep -q 'OpenGirl nursery trim fix' ghc-9.12.2/rts/sm/Storage.c
S=$W/ghc-9.12.2/rts
cc1() { "$CC" --target=x86_64-unknown-windows-gnu -D_UCRT -DTHREADED_RTS -O2 -fno-strict-aliasing \
          -fomit-frame-pointer -ffunction-sections -fdata-sections \
          -I "$S" -I "$S/include" -I "$S/sm" -I "$INC" -I "$G/mingw/include" -c "$1" -o "$2"; }
cc1 pristine/Storage.c out_pristine/Storage.thr_o 2> cc_pristine.err
cc1 "$S/sm/Storage.c" out_patched/Storage.thr_o 2> cc_patched.err
(cd stockm && "$AR" x "$ARCH" Storage.thr_o)
norm() { "$OD" -d --no-show-raw-insn "$1" | sed -E 's/^\s*[0-9a-f]+:\s*//; s/0x[0-9a-f]+ <([^+>]+)(\+0x[0-9a-f]+)?>/<\1>/g; s/# 0x[0-9a-f]+//; s/\(%rip\)//' | grep -v "^$\|file format\|Disassembly of"; }
norm stockm/Storage.thr_o > stock.dis; norm out_pristine/Storage.thr_o > pristine.dis; norm out_patched/Storage.thr_o > patched.dis
if ! diff -q stock.dis pristine.dis >/dev/null; then echo "FAIL step 3: pristine compile != installed stock member (flags do not reproduce the stock build); see $W/stock.dis vs pristine.dis"; exit 1; fi
awk '/^[0-9a-f]+ <.*>:$/{fn=$2} {print NR"\t"fn}' pristine.dis > fnmap
changed=$({ diff pristine.dis patched.dis || true; } | grep -o "^[0-9]*" | while read l; do awk -F'\t' -v L=$l '$1==L{print $2}' fnmap; done | sort -u | tr '\n' ' ')
echo "changed functions: [$changed]"
[ -n "$changed" ] || { echo "FAIL step 4: patched == pristine"; exit 1; }
for f in $changed; do
  case "$f" in "<resizeNurseriesEach>:"|"<resizeNurseriesFixed>:"|"<resizeNurseries>:") ;; *) echo "FAIL step 4: unexpected changed function $f"; exit 1;; esac
done
# Attempt 1 (08:48, BoxName): the changed-set above maps PRISTINE lines only, so a function the patch makes out-of-line is
# invisible to it; and 13 inserted lines shifted allocatePinned's CHECK() __LINE__ immediates (the patch now ends with
# #line 896). So also list functions added / removed: only resizeNurseriesEach may appear, nothing may vanish.
grep '^[0-9a-f]* <.*>:$' pristine.dis | awk '{print $2}' | sort > fn_pristine; grep '^[0-9a-f]* <.*>:$' patched.dis | awk '{print $2}' | sort > fn_patched
added=$(comm -13 fn_pristine fn_patched | tr '\n' ' '); removed=$(comm -23 fn_pristine fn_patched | tr '\n' ' ')
echo "added functions: [$added] removed functions: [$removed]"
[ -z "$removed" ] || { echo "FAIL step 4: functions removed: [$removed]"; exit 1; }
case "$added" in ""|"<resizeNurseriesEach>: ") ;; *) echo "FAIL step 4: unexpected added functions [$added]"; exit 1;; esac
cp out_patched/Storage.thr_o "$OUTOBJ"
rm -rf arm && mkdir -p arm/new && cp base.a arm/new.a && cp out_patched/Storage.thr_o arm/Storage.thr_o
(cd arm && "$AR" r new.a Storage.thr_o)
(cd arm/new && "$AR" x ../new.a)
d=$(cd arm && { diff <(cd ../base0 && md5sum * | sort -k2) <(cd new && md5sum * | sort -k2) || true; } | grep '^>' | awk '{print $3}' | tr -d '*' | tr '\n' ' ')
n=$("$AR" t arm/new.a | grep -c '^Storage.thr_o$')
[ "$d" = "Storage.thr_o " ] && [ "$n" = 1 ] || { echo "FAIL step 5: new archive differs from base in [$d] (Storage members=$n)"; exit 1; }
mkdir -p "$(dirname "$OUTLIB")"; cp arm/new.a "$OUTLIB"
echo "OK: base = stock + NonMovingMark only; control matched stock; patch confined to [$changed]; archive differs from base ONLY in Storage.thr_o"
sha256sum "$OUTOBJ" "$OUTLIB" "$PATCH"
