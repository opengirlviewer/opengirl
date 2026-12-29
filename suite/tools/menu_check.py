#!/usr/bin/env python3
"""menu_check.py - check that suite_menu.json agrees with the files it points at.

Stdlib only. Reads, never writes. Run from anywhere:

  python tools/menu_check.py [--suite-root DIR]

Checks (one line per problem; exit 0 = no problems, 1 = problems, 2 = a file could not be read):
  - "schema" is babysuite.menu.v1, and every id (rows, toggles, start_here, theme picker) is unique;
  - every gate a row names (gates, greyed_text_by_gate keys, when_gate_false.gate) is one that
    start.ps1's Write-Gates writes, and greyed_text_by_gate keys / when_gate_false.gate are in that row's gates;
  - every "kind": "claude" row has command "/<name>", runs tools/open_claude_code.ps1 with "-Command <name>",
    is gated on claude_on_path, and .claude/skills/<name>/SKILL.md exists;
  - start_here's command is a bare <name> (no slash), the row it presses runs tools/open_claude_code.ps1 gated
    on claude_on_path (start.ps1 appends "-Command <name>" itself), and its SKILL.md exists;
  - every folder in .claude/skills/ is on exactly one button;
  - every action script exists under the Suite folder, or is a target in EXPORT_MANIFEST.txt (copied in at start);
  - exit_codes keys are integers;
  - every ${...} placeholder is one the Suite fills in.
"""
from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

SCHEMA = "babysuite.menu.v1"
CLAUDE_SCRIPT = "tools/open_claude_code.ps1"
CLAUDE_GATE = "claude_on_path"
PLACEHOLDERS = {"winRect", "reserveBottom", "runtimeExe", "workspaceExe", "workspaceRoot", "picked", "suiteRoot"}
PLACEHOLDER_RE = re.compile(r"\$\{([^}]*)\}")


def gate_names(start_ps1: str) -> set[str]:
    """The keys of the 'gates = [ordered]@{ ... }' table inside start.ps1's Write-Gates function."""
    m = re.search(r"^function Write-Gates\b.*?^\}", start_ps1, re.S | re.M)
    if not m:
        return set()
    g = re.search(r"\bgates\s*=\s*\[ordered\]@\{(.*?)^\s*\}", m.group(0), re.S | re.M)
    if not g:
        return set()
    return set(re.findall(r"^\s*([A-Za-z_][A-Za-z0-9_]*)\s*=", g.group(1), re.M))


def manifest_targets(manifest: str) -> set[str]:
    """The <path in the Suite> side of each '<src> -> <dst> [kit]' line, with forward slashes."""
    out = set()
    for line in manifest.splitlines():
        line = line.split("#", 1)[0].strip()
        if "->" not in line:
            continue
        dst = line.split("->", 1)[1].split()
        if dst:
            out.add(dst[0].replace("\\", "/"))
    return out


def _strings(node, path="$"):
    """Every string in the menu (keys too), with a readable JSON path."""
    if isinstance(node, dict):
        for k, v in node.items():
            yield f"{path}.{k} (key)", k
            yield from _strings(v, f"{path}.{k}")
    elif isinstance(node, list):
        for i, v in enumerate(node):
            yield from _strings(v, f"{path}[{i}]")
    elif isinstance(node, str):
        yield path, node


def _rows(menu: dict):
    for si, s in enumerate(menu.get("sections") or []):
        for ri, r in enumerate(s.get("rows") or []):
            if isinstance(r, dict):
                yield f"sections[{si}].rows[{ri}]", r


def _command_arg(args) -> str | None:
    args = list(args or [])
    if "-Command" in args:
        i = args.index("-Command")
        return args[i + 1] if i + 1 < len(args) else ""
    return None


def check_menu(menu: dict, root: Path, gates: set[str], targets: set[str]) -> list[str]:
    """All problems found, one readable line each (empty = the menu agrees with the files)."""
    p: list[str] = []
    if menu.get("schema") != SCHEMA:
        p.append(f"schema is {menu.get('schema')!r}, expected {SCHEMA!r}")

    # Unique ids.
    ids: list[tuple[str, str]] = []
    if isinstance(menu.get("theme_picker"), dict):
        ids.append(("theme_picker", menu["theme_picker"].get("id")))
    if isinstance(menu.get("start_here"), dict):
        ids.append(("start_here", menu["start_here"].get("id")))
    for si, s in enumerate(menu.get("sections") or []):
        for ti, t in enumerate(s.get("toggles") or []):
            ids.append((f"sections[{si}].toggles[{ti}]", t.get("id")))
    for where, r in _rows(menu):
        ids.append((where, r.get("id")))
    seen: dict[str, str] = {}
    for where, i in ids:
        if not isinstance(i, str) or not i:
            p.append(f"{where}: missing id")
        elif i in seen:
            p.append(f"{where}: id {i!r} is also used by {seen[i]}")
        else:
            seen[i] = where

    # Gates, scripts, exit codes, Claude rows.
    skill_dir = root / ".claude" / "skills"
    buttons: dict[str, list[str]] = {}
    rows_by_id = {r.get("id"): r for _, r in _rows(menu)}

    def check_script(where, action):
        if not isinstance(action, dict):
            return
        s = action.get("script")
        if not isinstance(s, str) or not s:
            p.append(f"{where}: action has no script")
            return
        norm = s.replace("\\", "/")
        if not (root / norm).is_file() and norm not in targets:
            p.append(f"{where}: script {s} is not in the Suite folder and not an EXPORT_MANIFEST.txt target")

    for where, r in _rows(menu):
        rg = r.get("gates") or []
        if not isinstance(rg, list):
            p.append(f"{where}: gates is not a list")
            rg = []
        for g in rg:
            if g not in gates:
                p.append(f"{where}: gate {g!r} is not one start.ps1 writes")
        gbg = r.get("greyed_text_by_gate") or {}
        for g in gbg:
            if g not in gates:
                p.append(f"{where}: greyed_text_by_gate gate {g!r} is not one start.ps1 writes")
            if g not in rg:
                p.append(f"{where}: greyed_text_by_gate gate {g!r} is not in the row's gates")
        wgf = r.get("when_gate_false")
        if isinstance(wgf, dict):
            g = wgf.get("gate")
            if g not in gates:
                p.append(f"{where}: when_gate_false gate {g!r} is not one start.ps1 writes")
            if g not in rg:
                p.append(f"{where}: when_gate_false gate {g!r} is not in the row's gates")
            check_script(f"{where}.when_gate_false", wgf.get("action"))
        check_script(where, r.get("action"))
        for k in (r.get("exit_codes") or {}):
            if not re.fullmatch(r"-?[0-9]+", str(k)):
                p.append(f"{where}: exit_codes key {k!r} is not an integer")

        if r.get("kind") == "claude":
            cmd = r.get("command")
            if not isinstance(cmd, str) or not re.fullmatch(r"/[a-z0-9][a-z0-9-]*", cmd):
                p.append(f"{where}: command {cmd!r} is not /<name>")
                continue
            name = cmd[1:]
            buttons.setdefault(name, []).append(where)
            a = r.get("action") or {}
            if str(a.get("script", "")).replace("\\", "/") != CLAUDE_SCRIPT:
                p.append(f"{where}: a claude row must run {CLAUDE_SCRIPT}")
            arg = _command_arg(a.get("args"))
            if arg != name:
                p.append(f"{where}: -Command is {arg!r}, the command is {cmd}")
            if CLAUDE_GATE not in rg:
                p.append(f"{where}: a claude row must be gated on {CLAUDE_GATE}")
            if not (skill_dir / name / "SKILL.md").is_file():
                p.append(f"{where}: .claude/skills/{name}/SKILL.md is missing")

    sh = menu.get("start_here")
    if isinstance(sh, dict):
        cmd = sh.get("command")
        if not isinstance(cmd, str) or not re.fullmatch(r"[a-z0-9][a-z0-9-]*", cmd):
            p.append(f"start_here: command {cmd!r} is not a bare <name> (no slash)")
        else:
            buttons.setdefault(cmd, []).append("start_here")
            if not (skill_dir / cmd / "SKILL.md").is_file():
                p.append(f"start_here: .claude/skills/{cmd}/SKILL.md is missing")
        pr = rows_by_id.get(sh.get("presses"))
        if pr is None:
            p.append(f"start_here: presses {sh.get('presses')!r}, which is no row")
        else:
            a = pr.get("action") or {}
            if str(a.get("script", "")).replace("\\", "/") != CLAUDE_SCRIPT:
                p.append(f"start_here: the row it presses must run {CLAUDE_SCRIPT}")
            if _command_arg(a.get("args")) is not None:
                p.append("start_here: the row it presses already passes -Command (start.ps1 appends its own)")
            if CLAUDE_GATE not in (pr.get("gates") or []):
                p.append(f"start_here: the row it presses must be gated on {CLAUDE_GATE}")

    # Every skill folder on exactly one button.
    dirs = sorted(d.name for d in skill_dir.iterdir() if d.is_dir()) if skill_dir.is_dir() else []
    for d in dirs:
        n = len(buttons.get(d, []))
        if n != 1:
            p.append(f".claude/skills/{d}: on {n} buttons, expected exactly 1")

    # Placeholders.
    for where, s in _strings(menu):
        for name in PLACEHOLDER_RE.findall(s):
            if name not in PLACEHOLDERS:
                p.append(f"{where}: unknown placeholder " + "${" + name + "}")
    return p


def load(root: Path) -> tuple[dict, set[str], set[str]]:
    menu = json.loads((root / "suite_menu.json").read_text(encoding="utf-8"))
    gates = gate_names((root / "start.ps1").read_text(encoding="utf-8-sig"))
    man = root / "EXPORT_MANIFEST.txt"
    targets = manifest_targets(man.read_text(encoding="utf-8")) if man.is_file() else set()
    return menu, gates, targets


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Check suite_menu.json against the Suite's files.")
    ap.add_argument("--suite-root", type=Path, default=Path(__file__).resolve().parent.parent)
    a = ap.parse_args(argv)
    try:
        menu, gates, targets = load(a.suite_root)
    except (OSError, ValueError) as e:
        print(f"menu_check: cannot read the menu or start.ps1 under {a.suite_root}: {e.__class__.__name__}",
              file=sys.stderr)
        return 2
    if not gates:
        print("menu_check: found no gate names in start.ps1's Write-Gates", file=sys.stderr)
        return 2
    problems = check_menu(menu, a.suite_root, gates, targets)
    for line in problems:
        print("FAIL " + line)
    print("menu_check: OK" if not problems else f"menu_check: {len(problems)} problem(s)")
    return 0 if not problems else 1


if __name__ == "__main__":
    sys.exit(main())
