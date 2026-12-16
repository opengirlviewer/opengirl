#!/usr/bin/env python3
"""Selftest for github_issues.py. No network: fixtures only. Exit 0 = ALL PASS.
POS: the link and the list do what they say. NEG: bad repos/fields are refused. NEGCTRL: a broken
summarise (that keeps pull requests) is caught by the same checks, so the checks can fail.
"""
import json, random, sys, tempfile, urllib.parse
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
import github_issues as gi

fails = []
def check(name, cond):
    print(("PASS " if cond else "FAIL ") + name)
    if not cond: fails.append(name)

FIX = [
    {"number": 12, "title": "Orbit goes under the ground\n", "labels": [{"name": "open-problem"}, {"name": "good-first"}],
     "comments": 3, "updated_at": "2026-12-12T10:00:00Z", "html_url": "https://github.com/o/r/issues/12"},
    {"number": 13, "title": "a PR", "pull_request": {"url": "x"}, "labels": [], "html_url": "https://github.com/o/r/pull/13"},
    "junk",
]

# POS
check("parse https", gi.parse_repo("https://github.com/someone/OpenGirl.git") == ("someone", "OpenGirl"))
check("parse git@", gi.parse_repo("git@github.com:a-b/c.d") == ("a-b", "c.d"))
rows = gi.summarise(FIX)
check("PRs and junk dropped", [r["number"] for r in rows] == [12])
check("title newline stripped", rows[0]["title"] == "Orbit goes under the ground")
check("labels sorted", rows[0]["labels"] == ["good-first", "open-problem"])
check("format shows link", "https://github.com/o/r/issues/12" in gi.format_rows(rows))
check("format empty", gi.format_rows([]).startswith("No open issues"))
u = gi.issues_url("o", "r", ["open-problem", "good-first"], 30)
q = urllib.parse.parse_qs(urllib.parse.urlsplit(u).query)
check("api url labels+state", q["labels"] == ["open-problem,good-first"] and q["state"] == ["open"]
      and u.startswith("https://api.github.com/repos/o/r/issues?"))
nu = gi.new_issue_url("o", "r", "bug", "T x&y", {"build-id": "abcdef123", "receipt-id": "0123456789abcdef"})
nq = urllib.parse.parse_qs(urllib.parse.urlsplit(nu).query)
check("new url fields", nq == {"template": ["bug_report.yml"], "title": ["T x&y"],
                              "build-id": ["abcdef123"], "receipt-id": ["0123456789abcdef"]})
fu = gi.new_issue_url("o", "r", "feature", "", {"build-id": "abcdef1", "receipt-id": "0123456789abcdef"})
check("feature form drops receipt-id (field not in form)", "receipt-id" not in fu)

# Every prefilled field exists in its issue form (keeps the tool and .github/ in step).
tmpl_dir = Path(__file__).resolve().parents[2] / ".github" / "ISSUE_TEMPLATE"
for kind, fname in gi.TEMPLATES.items():
    text = (tmpl_dir / fname).read_text(encoding="utf-8")
    ids = {l.split("id:", 1)[1].strip() for l in text.splitlines() if l.strip().startswith("id:")}
    check(f"form {fname} has fields {gi.FORM_FIELDS[kind]}", set(gi.FORM_FIELDS[kind]) <= ids)

# receipt + build id discovery in a temp Suite folder
with tempfile.TemporaryDirectory() as d:
    root = Path(d)
    check("no receipt -> ''", gi.latest_receipt_id(root) == "")
    p = root / "runs" / "tests" / "a"; p.mkdir(parents=True)
    (p / "receipt.json").write_text(json.dumps({"id": "ab" * 32}))
    check("latest receipt id is 16 hex", gi.latest_receipt_id(root) == ("ab" * 8))
    (p / "receipt.json").write_text(json.dumps({"id": "not hex!"}))
    check("bad receipt id refused", gi.latest_receipt_id(root) == "")
    check("lock sha used when no checkout", gi.auto_build_id(root, {"sha": "1234567890abcdef1234"}) == "123456789")
    check("placeholder sha refused", gi.auto_build_id(root, {"sha": "0" * 40}) == "")
    # CLI: no repo -> 2; new prints a link and sends nothing
    check("cli no repo -> 2", gi.main(["--suite-root", d, "new"]) == 2)
    (root / "opengirl.lock").write_text(json.dumps({"repo": "https://github.com/o/r.git", "sha": "fedcba987654"}))
    check("cli new -> 0", gi.main(["--suite-root", d, "new", "--receipt-id", ""]) == 0)
    check("cli bad build id -> 2", gi.main(["--suite-root", d, "new", "--build-id", "zz"]) == 2)

# The checkout comes from .suite/gates.json paths.workspaceRoot (start.ps1 writes it; a Suite inside an OpenGirl clone).
import shutil, subprocess
if shutil.which("git"):
    with tempfile.TemporaryDirectory(ignore_cleanup_errors=True) as d2:
        clone = Path(d2) / "clone"; suite = clone / "suite"; (suite / ".suite").mkdir(parents=True)
        (clone / "opengirlH.cabal").write_text("cabal-version: 3.0\n")
        g = ["git", "-C", str(clone)]
        subprocess.run(g + ["init", "-q"], check=True)
        subprocess.run(g + ["-c", "user.name=t", "-c", "user.email=t@localhost", "commit", "-q", "--allow-empty",
                            "-m", "t"], check=True)
        head = subprocess.run(g + ["rev-parse", "--short=9", "HEAD"], capture_output=True, text=True).stdout.strip()
        (suite / ".suite" / "gates.json").write_text(json.dumps({"paths": {"workspaceRoot": str(clone)}}))
        check("build id = HEAD of gates.json's workspaceRoot", gi.auto_build_id(suite, {"sha": "1234567890abcdef1234"}) == head)
        (suite / ".suite" / "gates.json").write_text("{not json")
        check("unreadable gates.json -> lock sha", gi.auto_build_id(suite, {"sha": "1234567890abcdef1234"}) == "123456789")
else:
    print("SKIP build id from gates.json (no git on PATH)")

check("403 with requests left is not called a rate limit", "limit" not in gi.http_error_reason(403, "12"))
check("403 with none left is the rate limit", "60 an hour" in gi.http_error_reason(403, "0"))
check("404 means private", "private" in gi.http_error_reason(404, None))

# NEG
for bad in ["https://github.com/OWNER/opengirl.git", "https://gitlab.com/a/b", "https://github.com/a",
            "https://github.com/a/b/../c", "https://github.com/a/..", "javascript:alert(1)"]:
    check(f"refused repo {bad}", gi.parse_repo(bad) is None)
try:
    gi.new_issue_url("o", "r", "nope"); check("unknown kind refused", False)
except ValueError:
    check("unknown kind refused", True)
try:
    gi.new_issue_url("o", "r", "bug", "x" * 200, {"build-id": "a" * 9000}); check("long link refused", False)
except ValueError:
    check("long link refused", True)

# Property: 500 random titles/fields round-trip through the link exactly (seed 84).
rng = random.Random(84); ok = True
alphabet = "abc XYZ&=?#%+/\\\"'<>é中\n"
for _ in range(500):
    title = "".join(rng.choice(alphabet) for _ in range(rng.randrange(0, 60)))
    b = "".join(rng.choice("0123456789abcdef") for _ in range(rng.randrange(7, 41)))
    u = gi.new_issue_url("o", "r", "bug", title, {"build-id": b})
    qq = urllib.parse.parse_qs(urllib.parse.urlsplit(u).query, keep_blank_values=True)
    if qq.get("build-id") != [b] or (title and qq.get("title") != [title[:200]]) or qq["template"] != ["bug_report.yml"] \
       or not u.startswith("https://github.com/o/r/issues/new?"):
        ok = False; break
check("property: 500 random links round-trip", ok)

# NEGCTRL: a summarise that keeps PRs must fail the PR check.
broken = lambda items: [{"number": i.get("number")} for i in items if isinstance(i, dict)]
check("NEGCTRL broken summarise caught", [r["number"] for r in broken(FIX)] != [12])

print("ALL PASS" if not fails else f"{len(fails)} FAILED: {fails}")
sys.exit(0 if not fails else 1)
