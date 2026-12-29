#!/usr/bin/env python3
"""Selftest for docs_check.py. No network; temp copies only. Exit 0 = ALL PASS.
POS: the real AGENTS.md / CLAUDE.md agree with the menu, the SKILL.md files and suite_mcp.py; the parsers find
what those files hold. NEG: each kind of drift is reported. NEGCTRL: one command dropped from AGENTS.md, and a
fake tool added to suite_mcp.py (and, separately, to CLAUDE.md), each make the same checks FAIL on a temp copy
of the Suite folder, so the checks can fail.
"""
import io, json, shutil, sys, tempfile
from contextlib import redirect_stdout
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
import docs_check as dc

SUITE = Path(__file__).resolve().parent.parent
fails = []
def check(name, cond):
    print(("PASS " if cond else "FAIL ") + name)
    if not cond: fails.append(name)

def has(problems, text):
    return any(text in p for p in problems)

agents, claude, menu, git_cmds, tools = dc.load(SUITE)
cmds = dc.menu_commands(menu)

# POS
real = dc.check(agents, claude, menu, git_cmds, tools)
check("real docs agree with the menu, the skills and the tool server", real == [])
for p in real:
    print("   " + p)
skills = {"/" + d.name for d in (SUITE / ".claude" / "skills").iterdir() if d.is_dir()}
check(f"menu commands ({len(cmds)}) = skill folders ({len(skills)})", cmds == skills)
check("person-only = the four git commands",
      git_cmds == {"/connect-fork", "/pull-latest", "/new-branch", "/push-pr"})
check(f"suite_mcp.py tools found by ast ({len(tools)}), all suite_*", tools and all(t.startswith("suite_") for t in tools))
check("ast finds both @mcp.tool() and @mcp.tool, not other decorators",
      dc.mcp_tools("@mcp.tool()\nasync def a(): pass\n@mcp.tool\ndef b(): pass\n@other.tool()\ndef c(): pass\n"
                   "@mcp.resource()\ndef d(): pass\ndef e(): pass\n") == {"a", "b"})
check("number words", dc.as_number("Nine") == 9 and dc.as_number("14") == 14 and dc.as_number("many") is None)
check("count sentence wrapped over two lines still found",
      dc.count_word("The nine\nthat only read", r"\bThe (\w+) that only read\b") == (9, "nine"))
check("section stops at the next ## heading",
      dc.section("## A\nx `/a`\n## B\ny `/b`\n", "A") == "x `/a`\n")
buf = io.StringIO()
with redirect_stdout(buf):
    rc = dc.main(["--suite-root", str(SUITE)])
check("cli on the real Suite -> 0", rc == 0 and "docs_check: OK" in buf.getvalue())

# NEG: in-memory drift.
def run(a=agents, c=claude, m=menu, g=git_cmds, t=tools):
    return dc.check(a, c, m, g, t)

n_ro = len(cmds) - len(git_cmds) - 1
words = {v: k for k, v in dc.NUMBER_WORDS.items()}
ro_claude = f"The {words[n_ro]} read-only ones"
ro_agents = f"The {words[n_ro]} that only read"
check("fixture sentences present", ro_claude in claude and ro_agents in agents)
cases = [
    ("AGENTS.md lists a command the menu lacks",
     run(a=agents.replace("| `/pull-latest` |", "| `/pull-latest` `/pull-all` |")), "extra command(s) the menu has: /pull-all"),
    ("AGENTS.md has no ## Commands", run(a=agents.replace("## Commands", "## Buttons")), "no '## Commands' section"),
    ("CLAUDE.md read-only word stale", run(c=claude.replace(ro_claude, f"The {words[n_ro - 1]} read-only ones")),
     "read-only ones; the menu has"),
    ("AGENTS.md read-only word stale", run(a=agents.replace(ro_agents, f"The {words[n_ro + 1]} that only read")),
     "commands only read; the menu has"),
    ("AGENTS.md checkout-changing word stale",
     run(a=agents.replace("The four that change", "The three that change")), "commands change the checkout"),
    ("CLAUDE.md drops a git command from the person-only list",
     run(c=claude.replace("`/new-branch`, ", "")), "missing command(s) with disable-model-invocation: /new-branch"),
    ("CLAUDE.md git count word wrong", run(c=claude.replace("The four git ones", "The five git ones")),
     "says 'five' git ones"),
    ("CLAUDE.md names a command the menu lacks",
     run(c=claude.replace("(`/inspect-capture`, `/push-pr`, ...)", "(`/inspect-capture`, `/push-all`, ...)")),
     "the menu does not have: /push-all"),
    ("a fifth skill turns model invocation off", run(g=git_cmds | {"/selftests"}),
     "missing command(s) with disable-model-invocation: /selftests"),
    ("CLAUDE.md drops a tool", run(c=claude.replace("`suite_replay`, ", "")), "missing tool(s) suite_mcp.py defines: suite_replay"),
    ("no tools found in suite_mcp.py", run(t=set()), "no @mcp.tool() functions found"),
    ("menu gains a command", run(m=json.loads(json.dumps(menu).replace('"/selftests"', '"/selftests-all"'))),
     "missing command(s) the menu has: /selftests-all"),
]
for name, pr, text in cases:
    check(f"NEG {name} -> reported", has(pr, text))

# NEGCTRL: temp copies of the Suite folder, mutated; the same checks and the CLI must FAIL.
def temp_suite(d):
    dst = Path(d) / "suite"
    shutil.copytree(SUITE, dst, ignore=shutil.ignore_patterns("art", "__pycache__", ".suite", "runtime", "babygirl"))
    return dst

def edit(path, old, new):
    t = path.read_text(encoding="utf-8")
    assert old in t, old
    path.write_text(t.replace(old, new, 1), encoding="utf-8")

FAKE_TOOL = '\n\n@mcp.tool()\nasync def suite_fake_tool() -> str:\n    return "fake"\n'
negctrl = [
    ("one command dropped from AGENTS.md",
     lambda r: edit(r / "AGENTS.md", "| Selftests | `/selftests` |", "| Selftests | (gone) |"),
     "missing command(s) the menu has: /selftests"),
    ("a fake tool added to suite_mcp.py",
     lambda r: (r / "tools/mcp/suite_mcp.py").write_text((r / "tools/mcp/suite_mcp.py").read_text(encoding="utf-8")
                                                        + FAKE_TOOL, encoding="utf-8"),
     "missing tool(s) suite_mcp.py defines: suite_fake_tool"),
    ("a fake tool added to CLAUDE.md",
     lambda r: edit(r / "CLAUDE.md", "`suite_start_recording`.", "`suite_start_recording`, `suite_fake_tool`."),
     "extra tool(s) suite_mcp.py defines: suite_fake_tool"),
]
for name, mut, text in negctrl:
    with tempfile.TemporaryDirectory() as d:
        root = temp_suite(d)
        clean = dc.check(*dc.load(root))
        mut(root)
        pr = dc.check(*dc.load(root))
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = dc.main(["--suite-root", str(root)])
        check(f"NEGCTRL {name}: clean copy passes, mutant FAILS (cli exit 1)", clean == [] and has(pr, text) and rc == 1)

print("ALL PASS" if not fails else f"{len(fails)} FAILED: {fails}")
sys.exit(0 if not fails else 1)
