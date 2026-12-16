#!/usr/bin/env python3
"""Tests for tools/env_vars_check.py. One PASS/FAIL line per check; exit 0 = all pass.

1. The repo itself passes: every variable the code reads is in docs/ENV_VARS.md.
2. The extractors find each kind of read in small fake sources, and skip what is not a read
   (a PowerShell assignment, a batch variable the script sets itself, a comment).
3. NEGCTRL: a temp copy holding the real docs/ENV_VARS.md plus one planted read per language
   (Haskell direct, Haskell helper, C++, PowerShell, batch) must FAIL and name all five;
   the same tree with the five names added to its doc must PASS.
All names below are fake. Standard library only.
"""
import io
import os
import shutil
import sys
import tempfile
from contextlib import redirect_stdout

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import env_vars_check as evc  # noqa: E402

ROOT = os.path.normpath(os.path.join(HERE, os.pardir))
FAILS = []


def check(ok, label):
    print(("PASS " if ok else "FAIL ") + label)
    if not ok:
        FAILS.append(label)


def run(argv):
    buf = io.StringIO()
    with redirect_stdout(buf):
        rc = evc.main(argv)
    return rc, buf.getvalue()


def names(path, text):
    return {n for n, _lang, _line in evc.scan_text(path, text)}


# 1. the repo
rc, out = run(["--root", ROOT])
check(rc == 0, "repo: every variable read in code is listed in docs/ENV_VARS.md (" + out.strip().splitlines()[-1] + ")")

# 2. extractors
hs = '''module X where
a = lookupEnv "FAKE_HS_DIRECT"
b = getEnvDefault "FAKE_HS_DEFAULT" "1"
c = mapM lookupEnv ["FAKE_HS_LIST_A", "FAKE_HS_LIST_B"]
envKnob name dflt = unsafePerformIO $ do
  mv <- lookupEnv name
  pure (maybe dflt read mv)
d = envKnob "FAKE_HS_HELPER" 3
e = "OPENGIRL_FAKE_LITERAL"
f = "not an env name"
'''
got = names("src/X.hs", hs)
check({"FAKE_HS_DIRECT", "FAKE_HS_DEFAULT", "FAKE_HS_LIST_A", "FAKE_HS_LIST_B", "FAKE_HS_HELPER",
       "OPENGIRL_FAKE_LITERAL"} <= got, "haskell: direct, default, mapM list, helper and OPENGIRL_ literal reads found")
check("not an env name" not in got and "envKnob" not in got, "haskell: plain strings are not reads")

cpp = '''static bool on() { const char* e = getenv("FAKE_CPP_GETENV"); return e && e[0] == '1'; }
static int knob(const char* name, int d) { const char* v = std::getenv(name); return v ? atoi(v) : d; }
int a = knob("FAKE_CPP_HELPER", 4);
wchar_t buf[8]; DWORD n = GetEnvironmentVariableW(L"FAKE_CPP_WIDE", buf, 8);
char* p; size_t len; _dupenv_s(&p, &len, "FAKE_CPP_DUPENV");
'''
got = names("engine/x.cpp", cpp)
check({"FAKE_CPP_GETENV", "FAKE_CPP_HELPER", "FAKE_CPP_WIDE", "FAKE_CPP_DUPENV"} <= got,
      "c++: getenv, helper, GetEnvironmentVariableW and _dupenv_s reads found")

ps = '''# $env:FAKE_PS_IN_COMMENT is only a comment
$a = $env:FAKE_PS_READ
$env:FAKE_PS_WRITE = '1'
$env:FAKE_PS_LONGER_NAME = $x
if ($env:FAKE_PS_COMPARE -eq '0') { }
$b = [Environment]::GetEnvironmentVariable('FAKE_PS_DOTNET')
'''
got = names("tools/x.ps1", ps)
check({"FAKE_PS_READ", "FAKE_PS_COMPARE", "FAKE_PS_DOTNET"} <= got, "powershell: $env reads and GetEnvironmentVariable found")
check(not ({"FAKE_PS_WRITE", "FAKE_PS_LONGER_NAM", "FAKE_PS_LONGER_NAME", "FAKE_PS_IN_COMMENT"} & got),
      "powershell: assignments (no shortened-name match) and a comment are not reads")

bat = '''@echo off
REM set FAKE_BAT_REM=1 is only a comment, and so is %FAKE_BAT_REM_READ%
set "FAKE_BAT_LOCAL=%~dp0"
echo %FAKE_BAT_LOCAL% %1 %~dp0
if not defined FAKE_BAT_DEFINED echo no
echo %FAKE_BAT_READ%
for %%f in (*.txt) do echo %%f
'''
got = names("x.bat", bat)
check({"FAKE_BAT_DEFINED", "FAKE_BAT_READ"} <= got, "batch: %VAR% and 'if defined' reads found")
check(not ({"FAKE_BAT_LOCAL", "FAKE_BAT_REM", "FAKE_BAT_REM_READ", "f", "dp0"} & got),
      "batch: a variable the script sets, a REM line, %%f and %~dp0 are not reads")

# 3. NEGCTRL
PLANTED = {
    "src/Planted.hs": 'module Planted where\nx = lookupEnv "OPENGIRL_PLANTED_FAKE_HS"\n',
    "src/PlantedHelper.hs": ('module PlantedHelper where\nflagOn n = do\n  v <- lookupEnv n\n  pure (v == Just "1")\n'
                             'y = flagOn "PLANTED_FAKE_HELPER"\n'),
    "engine/planted.cpp": 'const char* p = getenv("PLANTED_FAKE_CPP");\n',
    "tools/planted.ps1": "$x = $env:PLANTED_FAKE_PS\n",
    "planted.bat": "@echo off\r\necho %PLANTED_FAKE_BAT%\r\n",
}
EXPECT = ["OPENGIRL_PLANTED_FAKE_HS", "PLANTED_FAKE_HELPER", "PLANTED_FAKE_CPP", "PLANTED_FAKE_PS", "PLANTED_FAKE_BAT"]
tmp = tempfile.mkdtemp(prefix="envvars_negctrl_")
try:
    os.makedirs(os.path.join(tmp, "docs"))
    shutil.copy(os.path.join(ROOT, "docs", "ENV_VARS.md"), os.path.join(tmp, "docs", "ENV_VARS.md"))
    for rel, body in PLANTED.items():
        dst = os.path.join(tmp, rel)
        os.makedirs(os.path.dirname(dst), exist_ok=True)
        with open(dst, "w", encoding="utf-8", newline="") as fh:
            fh.write(body)
    rc, out = run(["--root", tmp])
    check(rc == 1, "NEGCTRL: planted reads in a temp copy -> FAIL (exit 1)")
    check(all(f"FAIL {n} " in out for n in EXPECT), "NEGCTRL: the FAIL lines name all five planted variables")
    with open(os.path.join(tmp, "docs", "ENV_VARS.md"), "a", encoding="utf-8") as fh:
        fh.write("\n" + " ".join(f"`{n}`" for n in EXPECT) + "\n")
    rc, out = run(["--root", tmp])
    check(rc == 0, "control: the same tree with the five names added to its doc -> PASS")
finally:
    shutil.rmtree(tmp, ignore_errors=True)

print("ALL PASS" if not FAILS else f"{len(FAILS)} FAIL")
sys.exit(0 if not FAILS else 1)
