#!/usr/bin/env python3
"""Selftest for menu_check.py. No network; temp copies only. Exit 0 = ALL PASS.
POS: the real menu passes, and the parsers find what start.ps1 and EXPORT_MANIFEST.txt hold.
NEG: each broken menu (or Suite folder) is reported with the right line.
NEGCTRL: the four mutants (skill folder removed, unknown gate, -Command mismatch, duplicate id) each make the
same checks FAIL, so the checks can fail.
"""
import copy, io, json, shutil, sys, tempfile
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
import menu_check as mc

SUITE = Path(__file__).resolve().parent.parent
fails = []
def check(name, cond):
    print(("PASS " if cond else "FAIL ") + name)
    if not cond: fails.append(name)

def has(problems, text):
    return any(text in p for p in problems)

def claude_row(menu, rid):
    for s in menu["sections"]:
        for r in s.get("rows", []):
            if r.get("id") == rid:
                return r
    raise KeyError(rid)

# POS: the real Suite folder.
menu, gates, targets = mc.load(SUITE)
real = mc.check_menu(menu, SUITE, gates, targets)
check("real menu: no problems", real == [])
for p in real:
    print("   " + p)
check("gates found in Write-Gates include claude_on_path, runtime_ok, record_platform_ok",
      {"claude_on_path", "runtime_ok", "record_platform_ok"} <= gates)
check("'paths' / 'mode' keys are not gates", not ({"paths", "mode", "at", "runtimeExe"} & gates))
check("manifest targets include tools/replay.ps1", "tools/replay.ps1" in targets)
check("manifest targets: [kit] marker and comments dropped",
      "qc/qc_local.ps1" in targets and not any(t.startswith("#") or "[kit]" in t for t in targets))
skills = sorted(d.name for d in (SUITE / ".claude" / "skills").iterdir() if d.is_dir())
claude_cmds = sorted([r["command"][1:] for _, r in mc._rows(menu) if r.get("kind") == "claude"]
                     + [menu["start_here"]["command"]])
check(f"every skill folder ({len(skills)}) is one menu command ({len(claude_cmds)})", skills == claude_cmds)
buf = io.StringIO()
with redirect_stdout(buf):
    rc = mc.main(["--suite-root", str(SUITE)])
check("cli on the real Suite -> 0", rc == 0 and "menu_check: OK" in buf.getvalue())

# NEG: in-memory mutants, checked against the real Suite folder.
def run(mutate):
    m = copy.deepcopy(menu)
    mutate(m)
    return mc.check_menu(m, SUITE, gates, targets)

def set_cmd_arg(m, rid, val):
    a = claude_row(m, rid)["action"]["args"]
    a[a.index("-Command") + 1] = val

cases = [
    ("wrong schema", lambda m: m.__setitem__("schema", "babysuite.menu.v0"), "schema is"),
    ("command without slash", lambda m: claude_row(m, "inspect").__setitem__("command", "inspect-capture"),
     "is not /<name>"),
    ("claude row runs another script",
     lambda m: claude_row(m, "decode")["action"].__setitem__("script", "tools/play.ps1"), "must run"),
    ("claude row not gated on claude_on_path",
     lambda m: claude_row(m, "selftests").__setitem__("gates", ["runtime_ok"]), "gated on claude_on_path"),
    ("command names a skill with no folder",
     lambda m: (claude_row(m, "pull").__setitem__("command", "/pull-everything"),
                set_cmd_arg(m, "pull", "pull-everything")), "SKILL.md is missing"),
    ("two buttons on one skill",
     lambda m: (claude_row(m, "branch").__setitem__("command", "/push-pr"), set_cmd_arg(m, "branch", "push-pr")),
     "on 2 buttons"),
    ("missing script", lambda m: claude_row(m, "qc")["action"].__setitem__("script", "tools/no_such.ps1"),
     "not in the Suite folder"),
    ("missing when_gate_false script",
     lambda m: claude_row(m, "claude")["when_gate_false"]["action"].__setitem__("script", "tools/gone.ps1"),
     "when_gate_false: script"),
    ("greyed_text_by_gate key not in row gates",
     lambda m: claude_row(m, "record")["gates"].remove("record_platform_ok"), "not in the row's gates"),
    ("when_gate_false gate not in row gates",
     lambda m: claude_row(m, "claude")["when_gate_false"].__setitem__("gate", "runtime_ok"),
     "when_gate_false gate 'runtime_ok' is not in the row's gates"),
    ("exit code key not an integer", lambda m: claude_row(m, "replay")["exit_codes"].__setitem__("two", "x"),
     "is not an integer"),
    ("unknown placeholder", lambda m: claude_row(m, "replay")["action"]["args"].append("${captureDir}"),
     "unknown placeholder ${captureDir}"),
    ("start_here with a slash", lambda m: m["start_here"].__setitem__("command", "/start-here"),
     "not a bare <name>"),
    ("start_here presses no row", lambda m: m["start_here"].__setitem__("presses", "nope"), "which is no row"),
    ("start_here's row already passes -Command",
     lambda m: claude_row(m, "claude")["action"]["args"].extend(["-Command", "x"]), "already passes -Command"),
    ("missing id", lambda m: claude_row(m, "pull").pop("id"), "missing id"),
]
for name, mut, text in cases:
    pr = run(mut)
    check(f"NEG {name} -> reported", has(pr, text))

# NEGCTRL: the four named mutants, as temp copies of the Suite folder run through the same check (and the CLI).
def temp_suite(d):
    dst = Path(d) / "suite"
    shutil.copytree(SUITE, dst, ignore=shutil.ignore_patterns("art", "__pycache__", ".suite", "runtime", "babygirl"))
    return dst

def rewrite_menu(root, mutate):
    p = root / "suite_menu.json"
    m = json.loads(p.read_text(encoding="utf-8"))
    mutate(m)
    p.write_text(json.dumps(m, indent=2), encoding="utf-8")

negctrl = [
    ("skill dir removed", lambda r: shutil.rmtree(r / ".claude" / "skills" / "slow-frames"), "SKILL.md is missing"),
    ("unknown gate", lambda r: rewrite_menu(r, lambda m: claude_row(m, "replay")["gates"].append("runtime_okay")),
     "gate 'runtime_okay' is not one start.ps1 writes"),
    ("-Command mismatch", lambda r: rewrite_menu(r, lambda m: set_cmd_arg(m, "avatar_audit", "avatar-audits")),
     "-Command is 'avatar-audits'"),
    ("duplicate id", lambda r: rewrite_menu(r, lambda m: claude_row(m, "pull").__setitem__("id", "push_pr")),
     "id 'push_pr' is also used by"),
]
for name, mut, text in negctrl:
    with tempfile.TemporaryDirectory() as d:
        root = temp_suite(d)
        m0, g0, t0 = mc.load(root)
        clean = mc.check_menu(m0, root, g0, t0)
        mut(root)
        m2, g2, t2 = mc.load(root)
        pr = mc.check_menu(m2, root, g2, t2)
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = mc.main(["--suite-root", str(root)])
        check(f"NEGCTRL {name}: clean copy passes, mutant FAILS (cli exit 1)",
              clean == [] and has(pr, text) and rc == 1)

# A start.ps1 with no Write-Gates is a read error (2), not a pass.
with tempfile.TemporaryDirectory() as d:
    root = temp_suite(d)
    (root / "start.ps1").write_text("# nothing here\n", encoding="utf-8")
    buf = io.StringIO()
    with redirect_stdout(buf), redirect_stderr(buf):
        rc = mc.main(["--suite-root", str(root)])
    check("start.ps1 with no Write-Gates -> 2", rc == 2)

print("ALL PASS" if not fails else f"{len(fails)} FAILED: {fails}")
sys.exit(0 if not fails else 1)
