#!/usr/bin/env python3
"""Check that TROUBLESHOOTING.md quotes our scripts exactly.

Every message block in TROUBLESHOOTING.md (a ```text fence holding one line) must be followed by a line

    Printed by: `<repo path>` line <N>.

and the message must be found verbatim on line N of that file. A word in braces, like {path}, stands for text the
script fills in at run time: the literal pieces between the braces must appear on the line, in order. Where a script
adds a fixed prefix through a helper (qc_local.ps1's Say, fetch_runtime_dlls.ps1's Say and Fail), the prefix is
checked on the helper's own line and the rest on the cited line.

An entry for a message printed by another program (cabal, CMake, the linker, Windows) has no message block; it
names our line that runs into it as

    Our line that causes it: `<repo path>` line <N>:
    `<the text of that line>`.

(or "Our command that runs into it" / "Our line that copies ..."), and that quoted text must be on line N verbatim.

Usage: python3 tools/troubleshooting_check.py [--doc TROUBLESHOOTING.md] [--root <repo root>]
Prints one PASS/FAIL line per quote and a total. Exit 0 = every quote found, 1 = any failure.
"""
import argparse
import re
import sys
from pathlib import Path

# file -> [(prefix as printed, line where the helper adds it)], longest prefix first.
PREFIXES = {
    "tools/qc_local.ps1": [("[qc-local] ", 52)],
    "tools/fetch_runtime_dlls.ps1": [("[fetch-runtime] FAIL: ", 24), ("[fetch-runtime] ", 25)],
}
PLACEHOLDER = re.compile(r"\{[a-z][a-z0-9 _-]*\}")
PRINTED = re.compile(r"^Printed by: `([^`]+)` line (\d+)\.")
CAUSED = re.compile(r"`([^`]+)` line (\d+):\s*$")
MIN_PIECE = 6


def read_lines(root, rel, cache):
    if rel not in cache:
        p = root / rel
        cache[rel] = p.read_text(encoding="utf-8").replace("\r\n", "\n").split("\n") if p.is_file() else None
    return cache[rel]


def line_at(root, rel, n, cache):
    lines = read_lines(root, rel, cache)
    if lines is None:
        return None, "no such file"
    if n < 1 or n > len(lines):
        return None, "line %d is past the end (%d lines)" % (n, len(lines))
    return lines[n - 1], ""


def pieces_in_order(text, line):
    pos = 0
    for piece in text:
        i = line.find(piece, pos)
        if i < 0:
            return False
        pos = i + len(piece)
    return True


def check_message(root, msg, rel, n, cache):
    """Return '' when msg is found at rel:n, else the reason."""
    line, why = line_at(root, rel, n, cache)
    if line is None:
        return why
    body = msg
    for prefix, pline in PREFIXES.get(rel, []):
        if body.startswith(prefix):
            hl, why = line_at(root, rel, pline, cache)
            if hl is None or prefix not in hl:
                return "prefix %r not at its helper line %d" % (prefix, pline)
            body = body[len(prefix):]
            break
    pieces = [p for p in PLACEHOLDER.split(body) if p.strip()]
    if not pieces or max(len(p) for p in pieces) < MIN_PIECE:
        return "too little fixed text to check"
    if not pieces_in_order(pieces, line):
        return "text not on that line"
    return ""


def parse(doc_text):
    """Yield (kind, message_or_trigger, rel, line_no, doc_line) for every quote in the doc."""
    lines = doc_text.replace("\r\n", "\n").split("\n")
    out = []
    i = 0
    while i < len(lines):
        ln = lines[i]
        if ln.strip() == "```text":
            j = i + 1
            block = []
            while j < len(lines) and lines[j].strip() != "```":
                block.append(lines[j])
                j += 1
            k = j + 1
            while k < len(lines) and not lines[k].strip():
                k += 1
            m = PRINTED.match(lines[k]) if k < len(lines) else None
            if len(block) != 1:
                out.append(("bad", "a message block must hold exactly one line", "", 0, i + 1))
            elif not m:
                out.append(("bad", "message block not followed by a 'Printed by:' line", "", 0, i + 1))
            else:
                out.append(("printed", block[0].rstrip(), m.group(1), int(m.group(2)), i + 1))
            i = k + 1
            continue
        m = CAUSED.search(ln)
        if m and ("Our line" in ln or "Our command" in ln):
            nxt = lines[i + 1] if i + 1 < len(lines) else ""
            t = re.match(r"^`(.+)`\.\s*$", nxt)
            if t:
                out.append(("trigger", t.group(1), m.group(1), int(m.group(2)), i + 1))
            else:
                out.append(("bad", "trigger line not followed by `quoted text`.", "", 0, i + 1))
            i += 2
            continue
        i += 1
    return out


def run(doc_path, root, out=sys.stdout):
    doc_text = Path(doc_path).read_text(encoding="utf-8")
    cache = {}
    quotes = parse(doc_text)
    fails = 0
    for kind, text, rel, n, dl in quotes:
        if kind == "bad":
            why = text
        elif kind == "printed":
            why = check_message(root, text, rel, n, cache)
        else:
            line, why = line_at(root, rel, n, cache)
            if line is not None and text not in line:
                why = "text not on that line"
        tag = "%s:%d -> %s:%d (%s)" % (Path(doc_path).name, dl, rel or "?", n, kind)
        if why:
            fails += 1
            print("FAIL " + tag + ": " + why, file=out)
        else:
            print("PASS " + tag, file=out)
    if not quotes:
        print("FAIL no quotes found in " + str(doc_path), file=out)
        return 1
    print("%d quotes, %d failed" % (len(quotes), fails), file=out)
    return 1 if fails else 0


def main(argv=None):
    here = Path(__file__).resolve().parent.parent
    ap = argparse.ArgumentParser(description="Check TROUBLESHOOTING.md quotes against our scripts.")
    ap.add_argument("--doc", default=str(here / "TROUBLESHOOTING.md"))
    ap.add_argument("--root", default=str(here))
    a = ap.parse_args(argv)
    if not Path(a.doc).is_file():
        print("FAIL no such file: " + a.doc)
        return 1
    return run(a.doc, Path(a.root))


if __name__ == "__main__":
    sys.exit(main())
