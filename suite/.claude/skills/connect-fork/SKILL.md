---
description: Point the checkout at the person's own GitHub fork, using their own login.
disable-model-invocation: true
argument-hint: [fork URL]
---
# /connect-fork
Connect `opengirl\` to the person's own GitHub fork.
- **Needs first:** Git, the GitHub app for the command line (`gh`; missing: offer `winget install --id GitHub.cli
  --exact`), and the person signed in to GitHub with `gh auth
  login` themselves.
- **No `.git` in `opengirl\`** (OpenSuite Setup installs plain files): link it to GitHub first, as `CLAUDE.md` "The
  source folder has no git history yet" says, after a yes.
- **If it fails:** show the error; if it is about signing in, ask them to run `gh auth login` and try again.
1. Check `git` is installed and run `gh auth status` (GitHub CLI). If they are not signed in, tell them to run
   `gh auth login` themselves (their browser, their account). Never read, print or store a token.
2. With a fork URL (`$ARGUMENTS`): set `origin` to it and `upstream` to the official repo from `opengirl.lock`.
   Without one: offer `gh repo fork <official repo> --remote` (it creates the fork under their account; ask first).
3. Show `git remote -v` at the end.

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
