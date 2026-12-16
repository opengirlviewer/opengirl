#!/usr/bin/env python3
"""github_issues.py - list OpenGirl's open problems and open a prefilled issue.

Stdlib only. Reads the public GitHub REST API with no token, and never posts anything: "new" only builds the
link to GitHub's own new-issue form, filled in, and (with --open) opens it in the browser. The person reads the
form, attaches their log zip and presses Submit themselves, signed in as themselves.

  python tools/github_issues.py list [--label open-problem] [--label good-first] [--limit 30]
  python tools/github_issues.py new  [--kind bug|feature|open-problem] [--title T]
                                     [--build-id auto|<sha>] [--receipt-id latest|<id>] [--open]

The repository comes from opengirl.lock ("repo"), or --repo https://github.com/OWNER/NAME.
Exit codes: 0 ok, 2 bad arguments or no repo, 3 GitHub could not be read (offline, rate limit, private repo).
"""
from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path

API = "https://api.github.com"
TEMPLATES = {"bug": "bug_report.yml", "feature": "feature_request.yml", "open-problem": "open_problem.yml"}
# The fields each issue form has (the ids in .github/ISSUE_TEMPLATE/*.yml). Only these are prefilled.
FORM_FIELDS = {
    "bug": ("build-id", "receipt-id"),
    "feature": ("build-id",),
    "open-problem": ("build-id", "receipt-id"),
}
SHA_RE = re.compile(r"^[0-9a-f]{7,40}$")
RECEIPT_RE = re.compile(r"^[0-9a-f]{16,64}$")
MAX_URL = 8000  # GitHub refuses very long new-issue links; we stay well under.


def parse_repo(url: str) -> tuple[str, str] | None:
    """OWNER/NAME from a github.com URL (https or git@), or None. Placeholders like OWNER are refused."""
    m = re.match(r"^(?:https://github\.com/|git@github\.com:)([A-Za-z0-9-]+)/([A-Za-z0-9._-]+?)(?:\.git)?/?$",
                 url.strip())
    if not m or m.group(1) == "OWNER" or m.group(2) in (".", ".."):
        return None
    return m.group(1), m.group(2)


def suite_root() -> Path:
    return Path(__file__).resolve().parent.parent


def read_lock(root: Path) -> dict:
    p = root / "opengirl.lock"
    if not p.exists() and (root / "babygirl.lock").exists():  # [NAME-SCRUB] a Suite set up before the rename
        p = root / "babygirl.lock"
    try:
        return json.loads(p.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return {}


def issues_url(owner: str, name: str, labels: list[str], per_page: int) -> str:
    q = {"state": "open", "per_page": str(per_page), "sort": "updated", "direction": "desc"}
    if labels:
        q["labels"] = ",".join(labels)
    return f"{API}/repos/{owner}/{name}/issues?" + urllib.parse.urlencode(q)


def summarise(items: list[dict]) -> list[dict]:
    """Issues only (the issues API also returns pull requests), as small rows."""
    rows = []
    for it in items:
        if not isinstance(it, dict) or "pull_request" in it:
            continue
        rows.append({
            "number": it.get("number"),
            "title": str(it.get("title", "")).replace("\n", " ").strip(),
            "labels": sorted(str(l.get("name", "")) for l in it.get("labels", []) if isinstance(l, dict)),
            "comments": it.get("comments", 0),
            "updated": str(it.get("updated_at", ""))[:10],
            "url": it.get("html_url", ""),
        })
    return rows


def format_rows(rows: list[dict]) -> str:
    if not rows:
        return "No open issues with those labels."
    out = []
    for r in rows:
        labels = ", ".join(l for l in r["labels"] if l != "open-problem")
        out.append(f"#{r['number']:<5} {r['title'][:70]}"
                   + (f"  [{labels}]" if labels else "")
                   + f"  ({r['comments']} comments, updated {r['updated']})\n       {r['url']}")
    return "\n".join(out)


def http_error_reason(code: int, remaining) -> str:
    """Plain words for a failed read. 403 is only the hourly limit when GitHub says none are left."""
    if code in (403, 429) and str(remaining) == "0":
        return "GitHub's limit for reading without signing in (60 an hour) is used up; try again later"
    if code == 404:
        return "the repository is private or doesn't exist"
    return f"GitHub (or a network filter on the way) answered {code}"


def fetch_json(url: str, timeout: float = 15.0):
    req = urllib.request.Request(url, headers={
        "Accept": "application/vnd.github+json",
        "X-GitHub-Api-Version": "2022-11-28",
        "User-Agent": "opensuite-issues",  # generic: no name, address or machine in it
    })
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        return json.loads(resp.read().decode("utf-8"))


def new_issue_url(owner: str, name: str, kind: str, title: str = "", fields: dict | None = None) -> str:
    """GitHub's new-issue form for one template, with allowed fields filled. Builds a link; posts nothing."""
    if kind not in TEMPLATES:
        raise ValueError(f"unknown kind {kind!r}")
    q = {"template": TEMPLATES[kind]}
    if title:
        q["title"] = title[:200]
    for k, v in (fields or {}).items():
        if k in FORM_FIELDS[kind] and v:
            q[k] = v
    url = f"https://github.com/{owner}/{name}/issues/new?" + urllib.parse.urlencode(q)
    if len(url) > MAX_URL:
        raise ValueError("link too long; shorten the title")
    return url


def auto_build_id(root: Path, lock: dict) -> str:
    """The person's checkout HEAD if there is one, else the pinned sha from opengirl.lock; short form.
    The checkout is .suite/gates.json paths.workspaceRoot (start.ps1 writes it), else opengirl/ in the Suite folder."""
    work = root / "opengirl"
    try:
        w = json.loads((root / ".suite" / "gates.json").read_text(encoding="utf-8")).get("paths", {}).get("workspaceRoot")
        if w and (Path(w) / "opengirlH.cabal").is_file():
            work = Path(w)
    except (OSError, ValueError, AttributeError):
        pass
    if (work / ".git").exists():
        try:
            out = subprocess.run(["git", "-C", str(work), "rev-parse", "--short=9", "HEAD"],
                                 capture_output=True, text=True, timeout=10)
            if out.returncode == 0 and SHA_RE.match(out.stdout.strip()):
                return out.stdout.strip()
        except (OSError, subprocess.SubprocessError):
            pass
    sha = str(lock.get("sha", ""))
    return sha[:9] if SHA_RE.match(sha) and set(sha) != {"0"} else ""


def latest_receipt_id(root: Path) -> str:
    """The id (first 16 hex) of the newest runs/**/receipt.json (a result receipt, once the Suite writes them), or ''."""
    best = None
    for p in (root / "runs").glob("**/receipt.json"):
        try:
            t = p.stat().st_mtime
        except OSError:
            continue
        if best is None or t > best[0]:
            best = (t, p)
    if best is None:
        return ""
    try:
        rid = str(json.loads(best[1].read_text(encoding="utf-8")).get("id", ""))
    except (OSError, ValueError):
        return ""
    return rid[:16] if RECEIPT_RE.match(rid) else ""


def resolve_repo(a, lock) -> tuple[str, str] | None:
    return parse_repo(a.repo) if a.repo else parse_repo(str(lock.get("repo", "")))


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--repo", default="", help="https://github.com/OWNER/NAME (default: opengirl.lock)")
    ap.add_argument("--suite-root", default="", help=argparse.SUPPRESS)
    sub = ap.add_subparsers(dest="cmd", required=True)
    pl = sub.add_parser("list", help="list open issues (default label open-problem)")
    pl.add_argument("--label", action="append", default=None, help="repeatable; issues must carry all of them")
    pl.add_argument("--limit", type=int, default=30)
    pl.add_argument("--json", action="store_true", help="print rows as JSON")
    pn = sub.add_parser("new", help="print (and with --open, open) a prefilled new-issue link")
    pn.add_argument("--kind", choices=sorted(TEMPLATES), default="bug")
    pn.add_argument("--title", default="")
    pn.add_argument("--build-id", default="auto", help="auto, a commit sha, or '' for none")
    pn.add_argument("--receipt-id", default="latest", help="latest, a receipt id, or '' for none")
    pn.add_argument("--open", action="store_true", help="open the link in the default browser")
    a = ap.parse_args(argv)

    root = Path(a.suite_root) if a.suite_root else suite_root()
    lock = read_lock(root)
    repo = resolve_repo(a, lock)
    if repo is None:
        print("No GitHub repository: opengirl.lock has no real \"repo\" (or pass --repo https://github.com/OWNER/NAME).",
              file=sys.stderr)
        return 2
    owner, name = repo

    if a.cmd == "list":
        labels = a.label if a.label is not None else ["open-problem"]
        per_page = max(1, min(100, a.limit))
        try:
            data = fetch_json(issues_url(owner, name, labels, per_page))
        except urllib.error.HTTPError as e:
            why = http_error_reason(e.code, e.headers.get("X-RateLimit-Remaining") if e.headers else None)
            print(f"Could not read issues: {why}.", file=sys.stderr)
            return 3
        except (urllib.error.URLError, OSError, ValueError) as e:
            print(f"Could not read issues (offline?): {e}", file=sys.stderr)
            return 3
        rows = summarise(data if isinstance(data, list) else [])
        print(json.dumps(rows, indent=1) if a.json else format_rows(rows))
        return 0

    build = auto_build_id(root, lock) if a.build_id == "auto" else a.build_id.strip()
    receipt = latest_receipt_id(root) if a.receipt_id == "latest" else a.receipt_id.strip()
    if build and not SHA_RE.match(build):
        print("--build-id must be a commit sha (7-40 hex).", file=sys.stderr)
        return 2
    if receipt and not RECEIPT_RE.match(receipt):
        print("--receipt-id must be a receipt id (16+ hex).", file=sys.stderr)
        return 2
    try:
        url = new_issue_url(owner, name, a.kind, a.title, {"build-id": build, "receipt-id": receipt})
    except ValueError as e:
        print(str(e), file=sys.stderr)
        return 2
    print(url)
    print(f"Filled in: build id {build or '(none)'}, receipt id {receipt or '(none)'}. "
          "Nothing was sent; you check the form, attach a log zip and press Submit yourself.")
    if a.open:
        import webbrowser
        webbrowser.open(url)
    return 0


if __name__ == "__main__":
    sys.exit(main())
