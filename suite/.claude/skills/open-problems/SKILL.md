---
description: List OpenGirl's open problems on GitHub, and open a prefilled bug report or idea for the person to submit.
argument-hint: [list | bug | feature]
---
# /open-problems
Show what the project wants help with, or start a report. Uses `tools\github_issues.py` (stdlib Python, ships with
the Suite): it reads GitHub's public issue list without any login, and it never posts. A report is only ever a
filled-in GitHub form that the person reads, finishes and submits themselves, signed in as themselves.
- **Needs first:** an internet connection, Python 3.12 or newer (an installed Suite has its own: `python\python.exe`),
  and `opengirl.lock` (it names the project on GitHub). No GitHub login.
- **If it fails:** say why in the tool's own words, and give the project's Issues page on GitHub instead.
1. With `list` or no argument: run `python tools\github_issues.py list` (add `--label good-first` if they want an
   easy start). Show each problem as one line: number, title, labels, link. Offer to read one with them and point
   at the files its "Where to start" names in their checkout.
2. With `bug` or `feature`, or when they want to report something: ask for a one-line title, then run
   `python tools\github_issues.py new --kind <bug|feature> --title "<title>"`. It fills in the build id (their
   checkout, else the pinned build) and their newest receipt id (`runs\...\receipt.json`) if there is one. Show the
   link and what it filled in, then open it with `--open` only after they say yes.
3. Before they attach a log zip, offer to look through it with them for region and object names, chat or IM text,
   and paths with their user name, so they can remove anything they don't want public. (Avatar and group names and
   keys, their own included, print only as short tags such as `name#1a2b`; a music stream prints only its host.)
4. If the list can't be read, say why in the tool's words (offline, the hourly limit, or the repo is private) and
   give the repo's Issues page instead.
Never create, comment on, label or close an issue yourself, and never use a GitHub token for this command.

## Ground rules (every Suite command)
- Work from the Suite folder. The OpenGirl tools live in the person's checkout (`opengirl\` in these steps):
  `paths.workspaceRoot` in `.suite\gates.json`, which is `opengirl\` or the OpenGirl clone this Suite folder sits in.
  If there is none, say so and offer to clone the pinned tag named in `opengirl.lock`
  (`git clone --single-branch --branch <tag> <repo> opengirl`); clone only after they say yes.
- Before running a script, read its header or `--help` for its arguments. Show the command you are about to run.
- Never log in to Second Life, never read, print or store a password, token or key, and never commit, push or spend
  money without the person's explicit yes in this session.
- Recordings are private to the person who made them: report counts, sizes and names of things, never chat or IM text.
- Measure, then claim: say what the tool printed, with its numbers; if a step fails, show the error and stop.
