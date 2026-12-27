#!/usr/bin/env bash
# build_rts_hoistfix.sh -- regenerate AND verify integration/rts/NonMovingMark_hoistfix.obj and
# integration/rts/lib/libHSrts-1.0.2_thr.a (2026-09-25; run this one first, then build_rts_nurseryfix.sh).
# opengirlH.cabal links the exe with -Lintegration/rts/lib, which ghc searches BEFORE the package paths, so the exe resolves
# -lHSrts-1.0.2_thr to this copy: the stock archive with ONLY NonMovingMark.thr_o replaced.
# The installed RTS is never modified: no machine-global swap and no restore step.
#
# What it fixes: GHC 9.12.2 reads bd->flags as a plain field in needs_upd_rem_set_mark,
# clang hoists the load out of the spin-wait in updateRemembSetPushStack, and the loop can
# never see the concurrent marker set BF_MARKED (the 2026-07-24 / 08-01 / 08-08 freezes).
# The patch backports upstream's RELAXED_LOAD + atomic RMW.
#
# Steps, each checked:
#   1. official ghc-9.12.2-src.tar.xz -> rts/
#   2. apply the patch with autocrlf off (a bare `git apply` rewrites to CRLF)
#   3. compile PRISTINE and PATCHED NonMovingMark.c with the flags below
#   4. CONTROL: pristine disassembly must equal the installed archive's member, instruction
#      for instruction (normalised). This proves the flags reproduce the stock build.
#   5. patched vs pristine must differ ONLY in updateRemembSetPushStack/updateRemembSetPushTSO,
#      and the stock register-only spin (cmpl $2048,%r8d) must be gone
#   6. write integration/rts/NonMovingMark_hoistfix.obj
# After linking, check the EXE:
#   llvm-objdump -d --disassemble-symbols=updateRemembSetPushStack opengirl.exe
#   -> no "cmpl $2048, %r8d"; at least 4 "movzwl 46(" flag loads.
set -euo pipefail
G=${GHC_ROOT:-/c/ghcup/ghc/9.12.2}
W=${WORK:-$(mktemp -d)}
REPO=$(cd "$(dirname "$0")/../.." && pwd)
OD=$G/mingw/bin/llvm-objdump.exe; CC=$G/mingw/bin/clang.exe; AR=$G/mingw/bin/ar.exe
ARCH=$(ls $G/lib/*/rts-1.0.2/libHSrts-1.0.2_thr.a | head -1)
INC=$(ls -d $G/lib/*/rts-1.0.2/include | head -1)
cd "$W"
[ -f ghc-9.12.2-src.tar.xz ] || curl -sL -o ghc-9.12.2-src.tar.xz https://downloads.haskell.org/~ghc/9.12.2/ghc-9.12.2-src.tar.xz
rm -rf ghc-9.12.2 pristine out_pristine out_patched stockm && mkdir -p pristine out_pristine out_patched stockm
tar -xJf ghc-9.12.2-src.tar.xz ghc-9.12.2/rts
cp ghc-9.12.2/rts/sm/NonMovingMark.c pristine/NonMovingMark.c
(cd ghc-9.12.2 && git init -q . && git -c core.autocrlf=false -c core.eol=lf apply -p1 "$REPO/integration/rts/ghc-9.12.2-nonmoving-flags-hoist-fix.patch")
grep -q bgh_flags ghc-9.12.2/rts/sm/NonMovingMark.c
S=$W/ghc-9.12.2/rts
cc1() { "$CC" --target=x86_64-unknown-windows-gnu -D_UCRT -DTHREADED_RTS -O2 -fno-strict-aliasing \
          -fomit-frame-pointer -ffunction-sections -fdata-sections \
          -I "$S" -I "$S/include" -I "$S/sm" -I "$INC" -I "$G/mingw/include" -c "$1" -o "$2" 2>/dev/null; }
cc1 pristine/NonMovingMark.c out_pristine/NonMovingMark.thr_o
cc1 "$S/sm/NonMovingMark.c" out_patched/NonMovingMark.thr_o
(cd stockm && "$AR" x "$ARCH" NonMovingMark.thr_o)
norm() { "$OD" -d --no-show-raw-insn "$1" | sed -E 's/^\s*[0-9a-f]+:\s*//; s/0x[0-9a-f]+ <([^+>]+)(\+0x[0-9a-f]+)?>/<\1>/g; s/# 0x[0-9a-f]+//; s/\(%rip\)//' | grep -v "^$\|file format\|Disassembly of"; }
norm stockm/NonMovingMark.thr_o > stock.dis; norm out_pristine/NonMovingMark.thr_o > pristine.dis; norm out_patched/NonMovingMark.thr_o > patched.dis
if ! diff -q stock.dis pristine.dis >/dev/null; then echo "FAIL: pristine compile != installed stock member (flags do not reproduce the stock build)"; exit 1; fi
awk '/^[0-9a-f]+ <.*>:$/{fn=$2} {print NR"\t"fn}' pristine.dis > fnmap
changed=$({ diff pristine.dis patched.dis || true; } | grep -o "^[0-9]*" | while read l; do awk -F'\t' -v L=$l '$1==L{print $2}' fnmap; done | sort -u | tr '\n' ' ')
echo "changed functions: $changed"
case "$changed" in "<updateRemembSetPushStack>: <updateRemembSetPushTSO>: ") ;; *) echo "FAIL: unexpected changed set"; exit 1;; esac
if "$OD" -d --no-show-raw-insn --disassemble-symbols=updateRemembSetPushStack out_patched/NonMovingMark.thr_o | grep -q 'cmpl.*\$2048, %r8d'; then echo "FAIL: stock register-only spin still present"; exit 1; fi
cp out_patched/NonMovingMark.thr_o "$REPO/integration/rts/NonMovingMark_hoistfix.obj"
# 7. the archive the exe links (opengirlH.cabal: -Lintegration/rts/lib): a copy of the INSTALLED stock
#    archive with ONLY NonMovingMark.thr_o replaced. Proven below by a member-by-member diff.
mkdir -p "$REPO/integration/rts/lib"; LIB="$REPO/integration/rts/lib/libHSrts-1.0.2_thr.a"
cp "$ARCH" "$LIB"
rm -rf arm && mkdir -p arm/new arm/stock && cp out_patched/NonMovingMark.thr_o arm/NonMovingMark.thr_o
(cd arm && "$AR" r "$LIB" NonMovingMark.thr_o)
(cd arm/new && "$AR" x "$LIB") && (cd arm/stock && "$AR" x "$ARCH")
d=$(cd arm && { diff <(cd stock && md5sum * | sort -k2) <(cd new && md5sum * | sort -k2) || true; } | grep '^>' | awk '{print $3}' | tr -d '*')
n=$("$AR" t "$LIB" | grep -c '^NonMovingMark.thr_o$')
[ "$d" = "NonMovingMark.thr_o" ] && [ "$n" = 1 ] || { echo "FAIL: archive copy differs in [$d] (NonMovingMark members=$n)"; exit 1; }
echo "OK: control matched stock, patch confined to the two functions, spin reloads bd->flags; archive copy differs from stock ONLY in NonMovingMark.thr_o"
sha256sum "$REPO/integration/rts/NonMovingMark_hoistfix.obj" "$LIB"
