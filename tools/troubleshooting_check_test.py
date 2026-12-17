#!/usr/bin/env python3
"""Selftest for troubleshooting_check.py. No network. Exit 0 = ALL PASS.
POS: the real TROUBLESHOOTING.md passes against this checkout, and the helpers do what they say.
NEGCTRL: mutated copies of the doc (a changed word, a wrong line, a renamed file, a block with no citation, a changed
trigger) and a copy of the tree where a cited script gained a line must each FAIL the same check.
"""
import io
import shutil
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import troubleshooting_check as tc

ROOT = Path(__file__).resolve().parent.parent
DOC = ROOT / "TROUBLESHOOTING.md"
fails = []


def check(name, cond):
    print(("PASS " if cond else "FAIL ") + name)
    if not cond:
        fails.append(name)


def run_doc(text, root=ROOT):
    with tempfile.TemporaryDirectory() as d:
        p = Path(d) / "TROUBLESHOOTING.md"
        p.write_text(text, encoding="utf-8")
        buf = io.StringIO()
        rc = tc.run(p, root, out=buf)
    return rc, buf.getvalue()


def mutate(text, old, new):
    assert old in text, old
    return text.replace(old, new, 1)


base = DOC.read_text(encoding="utf-8")

# POS
rc, out = run_doc(base)
check("real doc passes (rc 0)", rc == 0)
n = sum(1 for l in out.splitlines() if l.startswith("PASS "))
check("real doc has at least 30 quotes (%d)" % n, n >= 30)
check("parse finds printed and trigger quotes",
      {k for k, *_ in tc.parse(base)} == {"printed", "trigger"})
cache = {}
check("placeholder pieces matched in order",
      tc.check_message(ROOT, "ERROR: Ninja not found at {path} (set OPENGIRL_NINJA, or put ninja on PATH)",
                       "build_engine.sh", 149, cache) == "")
check("helper prefix stripped and checked",
      tc.check_message(ROOT, "[qc-local] FAIL: cabal is not on PATH", "tools/qc_local.ps1", 169, cache) == "")
check("placeholder-only message refused",
      tc.check_message(ROOT, "{path}", "build_engine.sh", 149, cache) != "")
check("pieces out of order refused",
      tc.check_message(ROOT, "(set OPENGIRL_NINJA, or put ninja on PATH) {x} ERROR: Ninja not found at",
                       "build_engine.sh", 149, cache) != "")

# NEGCTRL: the same run on mutated docs must fail.
mutants = {
    "word changed in a message": mutate(base, "ERROR: cmake not found on PATH", "ERROR: CMake not found on PATH"),
    "wrong line number": mutate(base, "Printed by: `build_engine.sh` line 154.", "Printed by: `build_engine.sh` line 155."),
    "cited file renamed": mutate(base, "Printed by: `run.bat` line 8.", "Printed by: `tools/run.bat` line 8."),
    "message block with no citation": mutate(base, "Printed by: `run.bat` line 19.", "Printed in: `run.bat` line 19."),
    "two-line message block": mutate(base, "BUILD FAILED\n```", "BUILD FAILED\nmore\n```"),
    "trigger text changed": mutate(base, "`find_package(Vulkan REQUIRED)`.", "`find_package(Vulkan)`."),
    "prefix changed": mutate(base, "[qc-local] FAIL: cabal is not on PATH", "[qc_local] FAIL: cabal is not on PATH"),
}
for name, text in mutants.items():
    rc, out = run_doc(text)
    check("NEGCTRL %s -> FAIL" % name, rc == 1 and "FAIL " in out)

# NEGCTRL: a cited script that gained a line above the quote.
with tempfile.TemporaryDirectory() as d:
    troot = Path(d)
    for rel in {q[2] for q in tc.parse(base) if q[2]} | set(tc.PREFIXES):
        dst = troot / rel
        dst.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(ROOT / rel, dst)
    rc, _ = run_doc(base, troot)
    check("copied tree still passes (control)", rc == 0)
    q = troot / "tools" / "qc_local.ps1"
    lines = q.read_text(encoding="utf-8").split("\n")
    lines.insert(100, "# a new line")
    q.write_text("\n".join(lines), encoding="utf-8")
    rc, out = run_doc(base, troot)
    check("NEGCTRL script gained a line -> FAIL", rc == 1 and "tools/qc_local.ps1:121" in out)

print("ALL PASS" if not fails else "%d FAILED" % len(fails))
sys.exit(1 if fails else 0)
