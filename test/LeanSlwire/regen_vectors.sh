#!/bin/sh
# Regenerate test/LeanSlwire/vectors/{vectors,vectors_extra}.json from the Lean model of the UDP wire
# format (lean/slwire on the branch that holds the proofs) and check they are byte-identical to the
# copies here. The generator is deterministic (fixed seeds), so any difference means the model or the
# generator changed.
#   Usage, from the repo root:  sh test/LeanSlwire/regen_vectors.sh [path to a checkout that has lean/slwire]
#   Without a path it makes a temporary git worktree of SLWIRE_REF (default: commit 1224892cd, the model the
#   vectors here were made from; fetch it first).
#   Needs lake / Lean 4.20.0 (lean/slwire/lean-toolchain). Exit 0 = both files identical.
set -e
REF=${SLWIRE_REF:-1224892cd3076004b1d32593dcb9a1526984a7a8}
T=$(mktemp -d)
WT=""
cleanup() { if [ -n "$WT" ]; then git worktree remove --force "$WT" >/dev/null 2>&1 || true; fi; rm -rf "$T"; }
trap cleanup EXIT
if [ -n "$1" ]; then SRC=$1; else
  WT="$T/slwire"; git worktree add --detach "$WT" "$REF" >/dev/null 2>&1; SRC=$WT
fi
HERE=$(pwd)
cd "$SRC/lean/slwire"
lake build >/dev/null
lake exe vectors data/message_template.msg "$T/vectors.json"
lake exe vectors data/message_template.msg "$T/vectors_extra.json" --extra
cd "$HERE"
rc=0
for f in vectors.json vectors_extra.json; do
  if cmp -s "$T/$f" "test/LeanSlwire/vectors/$f"; then echo "[regen] $f: identical"
  else echo "[regen] $f: DIFFERS"; rc=1; fi
done
exit $rc
