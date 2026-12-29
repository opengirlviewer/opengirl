#!/usr/bin/env python3
"""docs_check.py - check that the Suite's two docs say what the menu, the commands and the tool server do.

Stdlib only. Reads, never writes.

  python tools/docs_check.py [--suite-root DIR]

Checks (one line per problem; exit 0 = no problems, 1 = problems, 2 = a file could not be read):
  - AGENTS.md "## Commands" names exactly the menu's commands (every `/name` in suite_menu.json: the claude rows
    plus start_here), no missing, no extra;
  - CLAUDE.md "## Suite commands" names, as the ones only the person starts, exactly the commands whose SKILL.md
    says 'disable-model-invocation: true', with the right count word ("The four git ones");
  - the read-only count words match the menu: commands - person-only - start-here (CLAUDE.md "The <n> read-only
    ones", AGENTS.md "The <n> that only read"), and AGENTS.md's "The <n> that change your checkout or push";
  - CLAUDE.md "## Tools you have" names exactly the @mcp.tool() functions in tools/mcp/suite_mcp.py (found with
    ast, so the server is never imported or run).
"""
from __future__ import annotations

import argparse
import ast
import json
import re
import sys
from pathlib import Path

NUMBER_WORDS = {w: i for i, w in enumerate(
    "zero one two three four five six seven eight nine ten eleven twelve thirteen fourteen fifteen sixteen "
    "seventeen eighteen nineteen twenty".split())}
CMD_RE = re.compile(r"`(/[a-z0-9][a-z0-9-]*)`")
START_HERE = "start-here"


def section(md: str, title: str) -> str | None:
    """The text under the first heading that starts with '## <title>', up to the next '## ' heading."""
    m = re.search(r"^## " + re.escape(title) + r"\b[^\n]*\n(.*?)(?=^## |\Z)", md, re.S | re.M)
    return m.group(1) if m else None


def menu_commands(menu: dict) -> set[str]:
    out = {r["command"] for s in menu.get("sections") or [] for r in s.get("rows") or []
           if isinstance(r, dict) and r.get("kind") == "claude" and isinstance(r.get("command"), str)}
    sh = menu.get("start_here")
    if isinstance(sh, dict) and isinstance(sh.get("command"), str):
        out.add("/" + sh["command"].lstrip("/"))
    return out


def person_only(root: Path) -> set[str]:
    """Commands whose SKILL.md frontmatter has 'disable-model-invocation: true'."""
    out = set()
    for f in sorted((root / ".claude" / "skills").glob("*/SKILL.md")):
        lines = f.read_text(encoding="utf-8").splitlines()
        if lines and lines[0].strip() == "---":
            for line in lines[1:]:
                if line.strip() == "---":
                    break
                if re.fullmatch(r"disable-model-invocation:\s*true\s*", line):
                    out.add("/" + f.parent.name)
    return out


def mcp_tools(source: str) -> set[str]:
    """Names of functions decorated with @mcp.tool() (or @mcp.tool)."""
    out = set()
    for node in ast.walk(ast.parse(source)):
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
            for d in node.decorator_list:
                f = d.func if isinstance(d, ast.Call) else d
                if isinstance(f, ast.Attribute) and f.attr == "tool" and isinstance(f.value, ast.Name) \
                        and f.value.id == "mcp":
                    out.add(node.name)
    return out


def count_word(text: str, pattern: str) -> tuple[int | None, str | None]:
    """(number, word) for the first match of pattern's (\\w+) group, or (None, None) if absent.
    A space in pattern matches any run of whitespace, so a sentence wrapped over two lines still matches."""
    m = re.search(pattern.replace(" ", r"\s+"), text, re.I)
    if not m:
        return None, None
    return as_number(m.group(1)), m.group(1)


def as_number(word: str) -> int | None:
    w = word.lower()
    return int(w) if w.isdigit() else NUMBER_WORDS.get(w)


def _diff(where: str, what: str, have: set[str], want: set[str]) -> list[str]:
    out = []
    if want - have:
        out.append(f"{where}: missing {what}: {', '.join(sorted(want - have))}")
    if have - want:
        out.append(f"{where}: extra {what}: {', '.join(sorted(have - want))}")
    return out


def check(agents: str, claude: str, menu: dict, git_cmds: set[str], tools: set[str]) -> list[str]:
    p: list[str] = []
    cmds = menu_commands(menu)
    if not cmds:
        p.append("suite_menu.json: no commands found")
    read_only = len(cmds) - len(git_cmds & cmds) - (1 if "/" + START_HERE in cmds else 0)

    # AGENTS.md
    sec = section(agents, "Commands")
    if sec is None:
        p.append("AGENTS.md: no '## Commands' section")
    else:
        p += _diff("AGENTS.md ## Commands", "command(s) the menu has", set(CMD_RE.findall(sec)), cmds)
    n, w = count_word(agents, r"\bThe (\w+) that only read\b")
    if n is None:
        p.append("AGENTS.md: no 'The <n> that only read' sentence")
    elif n != read_only:
        p.append(f"AGENTS.md: says '{w}' commands only read; the menu has {read_only} "
                 f"({len(cmds)} commands - {len(git_cmds & cmds)} person-only - {START_HERE})")
    n, w = count_word(agents, r"\bThe (\w+) that change your checkout or push\b")
    if n is None:
        p.append("AGENTS.md: no 'The <n> that change your checkout or push' sentence")
    elif n != len(git_cmds):
        p.append(f"AGENTS.md: says '{w}' commands change the checkout; {len(git_cmds)} have disable-model-invocation")

    # CLAUDE.md: Suite commands
    sec = section(claude, "Suite commands")
    if sec is None:
        p.append("CLAUDE.md: no '## Suite commands' section")
    else:
        n, w = count_word(sec, r"\bThe (\w+) read-only ones\b")
        if n is None:
            p.append("CLAUDE.md ## Suite commands: no 'The <n> read-only ones' sentence")
        elif n != read_only:
            p.append(f"CLAUDE.md ## Suite commands: says '{w}' read-only ones; the menu has {read_only} "
                     f"({len(cmds)} commands - {len(git_cmds & cmds)} person-only - {START_HERE})")
        m = re.search(r"\bThe\s+(\w+)\s+git\s+ones\s+\(([^)]*)\)\s+only\s+the\s+person\s+starts\b", sec)
        if not m:
            p.append("CLAUDE.md ## Suite commands: no 'The <n> git ones (...) only the person starts' sentence")
        else:
            named = set(CMD_RE.findall(m.group(2)))
            p += _diff("CLAUDE.md ## Suite commands (person-only)", "command(s) with disable-model-invocation",
                       named, git_cmds)
            if as_number(m.group(1)) != len(git_cmds):
                p.append(f"CLAUDE.md ## Suite commands: says '{m.group(1)}' git ones; {len(git_cmds)} have "
                         "disable-model-invocation")
        extra = set(CMD_RE.findall(sec)) - cmds
        if extra:
            p.append("CLAUDE.md ## Suite commands: names command(s) the menu does not have: "
                     + ", ".join(sorted(extra)))

    # CLAUDE.md: Tools you have
    sec = section(claude, "Tools you have")
    if sec is None:
        p.append("CLAUDE.md: no '## Tools you have' section")
    else:
        named = set(re.findall(r"`(suite_[a-z0-9_]+)`", sec))
        if not tools:
            p.append("tools/mcp/suite_mcp.py: no @mcp.tool() functions found")
        p += _diff("CLAUDE.md ## Tools you have", "tool(s) suite_mcp.py defines", named, tools)
    return p


def load(root: Path) -> tuple[str, str, dict, set[str], set[str]]:
    agents = (root / "AGENTS.md").read_text(encoding="utf-8")
    claude = (root / "CLAUDE.md").read_text(encoding="utf-8")
    menu = json.loads((root / "suite_menu.json").read_text(encoding="utf-8"))
    tools = mcp_tools((root / "tools" / "mcp" / "suite_mcp.py").read_text(encoding="utf-8"))
    return agents, claude, menu, person_only(root), tools


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Check AGENTS.md and CLAUDE.md against the menu and the tool server.")
    ap.add_argument("--suite-root", type=Path, default=Path(__file__).resolve().parent.parent)
    a = ap.parse_args(argv)
    try:
        loaded = load(a.suite_root)
    except (OSError, ValueError, SyntaxError) as e:
        print(f"docs_check: cannot read the Suite docs under {a.suite_root}: {e.__class__.__name__}", file=sys.stderr)
        return 2
    problems = check(*loaded)
    for line in problems:
        print("FAIL " + line)
    print("docs_check: OK" if not problems else f"docs_check: {len(problems)} problem(s)")
    return 0 if not problems else 1


if __name__ == "__main__":
    sys.exit(main())
