#!/usr/bin/env python3
"""Check that every environment variable the code reads is listed in docs/ENV_VARS.md.

What counts as a read:
  Haskell (.hs)      lookupEnv / getEnv / getEnvDefault "NAME"; mapM lookupEnv ["A", "B"];
                     a call `f "NAME"` where f is a local helper that passes its argument to
                     lookupEnv / getEnv; any whole string literal "OPENGIRL_..." (helpers that
                     build or forward the name are many, and every such literal names a variable).
  C / C++            getenv / og_getenv (engine/opengirl_env.h) / _wgetenv / secure_getenv / GetEnvironmentVariable[A|W] / _dupenv_s
                     with a literal name; a call to a local helper that passes its parameter to
                     getenv; any whole string literal "OPENGIRL_...".
  PowerShell (.ps1)  $env:NAME that is not an assignment; [Environment]::GetEnvironmentVariable('NAME').
  Batch (.bat .cmd)  %NAME%, !NAME! and `if defined NAME`, except names the same file sets itself
                     (set NAME=..., set /a, set /p, for %%x) and the command-line arguments.

The doc lists a name by writing it in backticks anywhere in the file (case-insensitive, as on Windows).

Usage:
  python3 tools/env_vars_check.py [--root DIR] [--doc PATH]   check; exit 1 if a read name is missing
  python3 tools/env_vars_check.py --list [--root DIR]         print name<TAB>lang<TAB>file:line, one per read
Prints file:line and the variable NAME only, never a variable's value. Standard library only.
"""
import argparse
import os
import re
import subprocess
import sys

HS_EXT = {".hs", ".lhs"}
CPP_EXT = {".c", ".cc", ".cpp", ".cxx", ".h", ".hh", ".hpp", ".inl", ".inc"}
PS_EXT = {".ps1", ".psm1"}
BAT_EXT = {".bat", ".cmd"}

# Folders that are never code that ships: history, generated output, vendored code, evidence.
SKIP_TOP = re.compile(r"^(archive|memory|node_modules|\.git|_.*|build_backup.*|evidence.*|perf_s\d+|screenshots)$")
SKIP_ANY = re.compile(r"^(engine/vendor|engine/build[^/]*)(/|$)")

NAME = r"[A-Za-z_][A-Za-z0-9_]*"
HS_DIRECT = re.compile(r"\b(?:lookupEnv|getEnv|getEnvDefault)\s*\(?\s*\"(" + NAME + r")\"")
HS_LIST = re.compile(r"\b(?:mapM|mapM_|forM|forM_|traverse)\s+(?:lookupEnv|getEnv)\s+\[([^\]]*)\]")
HS_HELPER_DEF = re.compile(r"^\s*([a-z][A-Za-z0-9_']*)\s+([a-z][A-Za-z0-9_']*)\b[^=\n]*?=(?!=)")
CPP_DIRECT = re.compile(
    r"\b(?:std::)?(?:og_getenv|getenv|_wgetenv|secure_getenv|GetEnvironmentVariable[AW]?)\s*\(\s*L?\"(" + NAME + r")\"")
CPP_DUPENV = re.compile(r"\b_w?dupenv_s\s*\([^;]*?L?\"(" + NAME + r")\"")
CPP_HELPER_DEF = re.compile(
    r"\b([A-Za-z_][A-Za-z0-9_]*)\s*\(\s*(?:const\s+)?(?:char|wchar_t|std::string|std::string_view)\s*(?:const\s*)?[*&]?\s*"
    r"([A-Za-z_][A-Za-z0-9_]*)\s*[,)]")
BG_LITERAL = re.compile(r"\"(OPENGIRL_[A-Z0-9_]*[A-Z0-9])\"")
PS_ENV = re.compile(r"\$env:(" + NAME + r")(?![A-Za-z0-9_])(?!\s*[+\-*/]?=(?!=))", re.I)
PS_GETENV = re.compile(r"\[(?:System\.)?Environment\]::GetEnvironmentVariable\(\s*['\"](" + NAME + r")['\"]", re.I)
BAT_PCT = re.compile(r"(?<!%)%(" + NAME + r")(?::[^%]*)?%")
BAT_BANG = re.compile(r"!(" + NAME + r")(?::[^!]*)?!")
BAT_DEFINED = re.compile(r"\bif\s+(?:/i\s+)?(?:not\s+)?defined\s+(" + NAME + r")", re.I)
BAT_SET = re.compile(r"\bset\s+(?:/[ap]\s+)?\"?(" + NAME + r")\s*=", re.I)
BAT_FOR = re.compile(r"\bfor\b[^%]*%%(\w)", re.I)


def iter_files(root):
    """Yield repo-relative paths: tracked files when root is a git checkout, else every file."""
    try:
        out = subprocess.run(["git", "-C", root, "ls-files", "-z"], capture_output=True, check=True).stdout
        paths = [p.decode("utf-8", "surrogateescape") for p in out.split(b"\0") if p]
        if not paths:
            raise ValueError
    except (OSError, subprocess.CalledProcessError, ValueError):
        paths = []
        for d, dirs, files in os.walk(root):
            dirs[:] = [x for x in dirs if x != ".git"]
            for f in files:
                paths.append(os.path.relpath(os.path.join(d, f), root).replace(os.sep, "/"))
    for p in sorted(paths):
        top = p.split("/", 1)[0]
        if "/" in p and SKIP_TOP.match(top):
            continue
        if "/" not in p and top.startswith("_"):
            continue
        if SKIP_ANY.match(p):
            continue
        ext = os.path.splitext(p)[1].lower()
        if ext in HS_EXT or ext in CPP_EXT or ext in PS_EXT or ext in BAT_EXT:
            yield p


def read_text(path):
    with open(path, "rb") as fh:
        data = fh.read()
    if b"\0" in data[:4096]:
        return None
    return data.decode("utf-8", "replace")


def line_of(text, pos):
    return text.count("\n", 0, pos) + 1


def hs_helpers(text):
    """Names of helpers in this file that pass their first argument to lookupEnv / getEnv."""
    lines = text.split("\n")
    found = set()
    for i, ln in enumerate(lines):
        m = HS_HELPER_DEF.match(ln)
        if not m:
            continue
        fn, arg = m.group(1), m.group(2)
        body = "\n".join(lines[i:i + 7])
        if re.search(r"\b(?:lookupEnv|getEnv)\s*\(?\s*(?:\(?\s*T\.unpack\s+)?" + re.escape(arg) + r"\b", body):
            found.add(fn)
    found.discard("where")
    return found


def cpp_helpers(text):
    found = set()
    for m in CPP_HELPER_DEF.finditer(text):
        fn, arg = m.group(1), m.group(2)
        if fn in ("og_getenv", "getenv", "_wgetenv", "secure_getenv", "if", "while", "for", "switch", "return", "sizeof"):
            continue
        body = text[m.end():m.end() + 600]
        if re.search(r"\b(?:std::)?(?:og_getenv|getenv|_wgetenv|secure_getenv|GetEnvironmentVariable[AW]?)\s*\(\s*"
                     + re.escape(arg) + r"\b(?:\.c_str\(\))?", body):
            found.add(fn)
    return found


def scan_text(path, text):
    """Return a list of (name, lang, line) reads in one file."""
    ext = os.path.splitext(path)[1].lower()
    reads = []
    if ext in HS_EXT:
        for m in HS_DIRECT.finditer(text):
            reads.append((m.group(1), "hs", line_of(text, m.start())))
        for m in HS_LIST.finditer(text):
            for n in re.findall(r"\"(" + NAME + r")\"", m.group(1)):
                reads.append((n, "hs", line_of(text, m.start())))
        for fn in hs_helpers(text):
            for m in re.finditer(r"\b" + re.escape(fn) + r"\s+\"(" + NAME + r")\"", text):
                reads.append((m.group(1), "hs", line_of(text, m.start())))
        for m in BG_LITERAL.finditer(text):
            reads.append((m.group(1), "hs", line_of(text, m.start())))
    elif ext in CPP_EXT:
        for rx in (CPP_DIRECT, CPP_DUPENV):
            for m in rx.finditer(text):
                reads.append((m.group(1), "cpp", line_of(text, m.start())))
        for fn in cpp_helpers(text):
            for m in re.finditer(r"\b" + re.escape(fn) + r"\s*\(\s*L?\"(" + NAME + r")\"", text):
                reads.append((m.group(1), "cpp", line_of(text, m.start())))
        for m in BG_LITERAL.finditer(text):
            reads.append((m.group(1), "cpp", line_of(text, m.start())))
    elif ext in PS_EXT:
        # whole-line comments are not reads (line numbers are kept)
        text = "\n".join("" if ln.lstrip().startswith("#") else ln for ln in text.split("\n"))
        for rx in (PS_ENV, PS_GETENV):
            for m in rx.finditer(text):
                reads.append((m.group(1), "ps1", line_of(text, m.start())))
    elif ext in BAT_EXT:
        text = "\n".join("" if re.match(r"\s*@?(?:rem\b|::)", ln, re.I) else ln for ln in text.split("\n"))
        local = {m.group(1).upper() for m in BAT_SET.finditer(text)}
        local |= {m.group(1).upper() for m in BAT_FOR.finditer(text)}
        for rx in (BAT_PCT, BAT_BANG, BAT_DEFINED):
            for m in rx.finditer(text):
                if m.group(1).upper() not in local:
                    reads.append((m.group(1), "bat", line_of(text, m.start())))
    seen, out = set(), []
    for r in reads:
        key = (r[0].upper(), r[2])
        if key not in seen:
            seen.add(key)
            out.append(r)
    return out


def scan_tree(root):
    """Return {NAME_UPPER: [(name, lang, path, line), ...]} for every read under root."""
    found = {}
    for p in iter_files(root):
        text = read_text(os.path.join(root, p))
        if text is None:
            continue
        for name, lang, line in scan_text(p, text):
            found.setdefault(name.upper(), []).append((name, lang, p, line))
    return found


def doc_names(doc_path):
    with open(doc_path, encoding="utf-8") as fh:
        text = fh.read()
    return {t.upper() for t in re.findall(r"`(" + NAME + r")`", text)}


def legacy_prefix(root):
    """The pre-rename setting prefix, read from engine/opengirl_env.h (None if not found)."""
    try:
        with open(os.path.join(root, "engine", "opengirl_env.h"), encoding="utf-8") as fh:
            m = re.search(r'#define\s+OPENGIRL_ENV_LEGACY_PREFIX\s+"([A-Z_]+)"', fh.read())
        return m.group(1) if m else None
    except OSError:
        return None


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.strip().splitlines()[0])
    ap.add_argument("--root", default=os.path.join(os.path.dirname(os.path.abspath(__file__)), os.pardir))
    ap.add_argument("--doc", default=None, help="default: <root>/docs/ENV_VARS.md")
    ap.add_argument("--list", action="store_true", help="print every read instead of checking")
    args = ap.parse_args(argv)
    root = os.path.abspath(args.root)
    found = scan_tree(root)
    if args.list:
        for key in sorted(found):
            for name, lang, p, line in found[key]:
                print(f"{name}\t{lang}\t{p}:{line}")
        return 0
    doc = args.doc or os.path.join(root, "docs", "ENV_VARS.md")
    if not os.path.isfile(doc):
        print(f"FAIL doc not found: {doc}")
        return 1
    listed = doc_names(doc)
    # [NAME-SCRUB 2026-12-16] a read of a pre-rename name (a compat fallback, e.g. in
    # launch_ellie.bat) counts as listed when its OPENGIRL_ name is listed. The old prefix is
    # taken from engine/opengirl_env.h, the one place C code spells it.
    legacy = legacy_prefix(root)
    if legacy:
        listed = listed | {k for k in found if k.startswith(legacy) and "OPENGIRL_" + k[len(legacy):] in listed}
    missing = sorted(k for k in found if k not in listed)
    for k in missing:
        name, lang, p, line = found[k][0]
        print(f"FAIL {name} read at {p}:{line} is not in {os.path.relpath(doc, root)}")
    print(f"{'PASS' if not missing else 'FAIL'} {len(found) - len(missing)}/{len(found)} variables read in code are listed")
    return 1 if missing else 0


if __name__ == "__main__":
    sys.exit(main())
