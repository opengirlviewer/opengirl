#!/usr/bin/env python3
"""Run every Python check the Suite has, with this Python, and print one PASS/FAIL row per file.

Runs:
  - every *_test.py under the Suite's tools/ folder (any depth), and
  - every *_test.py that EXPORT_MANIFEST.txt ships (the capture reader tests): from the OpenGirl checkout
    this Suite folder sits in when it is there (the original), otherwise the shipped copy in tools/readers/.
Each test is a plain script: exit 0 = PASS, anything else (or no exit within --timeout seconds) = FAIL.
A FAIL row is followed by the last lines the test printed.

Exit: 0 = every test passed; 1 = a test failed, or no test was found.
Python 3 standard library only; needs no network, no PowerShell and no viewer, so it runs on Linux too.

Usage: python suite/tools/run_suite_checks.py [--timeout SECONDS]
"""
import argparse
import subprocess
import sys
import time
from pathlib import Path

SUITE = Path(__file__).resolve().parent.parent      # the Suite folder (suite/ in a checkout)
TAIL_LINES = 15


def manifest_tests():
    """-> [(src, dst)] for the *_test.py lines of EXPORT_MANIFEST.txt (paths as written there)."""
    manifest = SUITE / "EXPORT_MANIFEST.txt"
    if not manifest.exists():
        return []
    out = []
    for line in manifest.read_text(encoding="utf-8").splitlines():
        if line.lstrip().startswith("#") or "->" not in line:
            continue
        src, dst = (part.strip() for part in line.split("->", 1))
        dst = dst.split()[0] if dst else dst            # drop a trailing [kit]
        if src.endswith("_test.py"):
            out.append((src, dst))
    return out


def find_tests():
    """-> sorted list of test paths to run, each once."""
    found = {p.resolve() for p in (SUITE / "tools").rglob("*_test.py") if "__pycache__" not in p.parts}
    for src, dst in manifest_tests():
        original = (SUITE.parent / src).resolve()
        copy = (SUITE / dst).resolve()
        if original.is_file():          # in a checkout: run the original, not the copy start.ps1 made of it
            found.discard(copy)
            found.add(original)
        elif copy.is_file():
            found.add(copy)
    return sorted(found)


def show(path):
    for base in (SUITE.parent, SUITE):
        try:
            return path.relative_to(base).as_posix()
        except ValueError:
            continue
    return str(path)


def main():
    ap = argparse.ArgumentParser(description="run the Suite's Python checks")
    ap.add_argument("--timeout", type=int, default=600, help="seconds one test may take (default 600)")
    args = ap.parse_args()
    tests = find_tests()
    if not tests:
        print(f"FAIL no *_test.py found under {show(SUITE / 'tools')} or in EXPORT_MANIFEST.txt")
        return 1
    failed = 0
    for test in tests:
        start = time.monotonic()
        try:
            proc = subprocess.run([sys.executable, str(test)], cwd=str(test.parent), capture_output=True,
                                  text=True, errors="replace", timeout=args.timeout)
            ok, output = proc.returncode == 0, proc.stdout + proc.stderr
            why = "" if ok else f"exit {proc.returncode}"
        except subprocess.TimeoutExpired as exc:
            ok, why = False, f"no exit after {args.timeout} s"
            output = exc.stdout or ""
            if isinstance(output, bytes):           # TimeoutExpired may hold bytes even with text=True
                output = output.decode("utf-8", "replace")
        secs = time.monotonic() - start
        print(f"{'PASS' if ok else 'FAIL'}  {show(test)}  ({secs:.1f} s{', ' + why if why else ''})")
        if not ok:
            failed += 1
            for line in output.strip().splitlines()[-TAIL_LINES:]:
                print(f"      | {line}")
    print(f"{len(tests)} tests: {len(tests) - failed} PASS, {failed} FAIL")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
