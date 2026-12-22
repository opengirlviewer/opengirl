---
description: Start a branch for a change.
disable-model-invocation: true
argument-hint: [what the change is]
---
# /new-branch
Start a branch in `opengirl\`.
- **Needs first:** Git, and the person's own copy of OpenGirl (`opengirl\`).
- **No `.git` in `opengirl\`** (OpenSuite Setup installs plain files): link it to GitHub first, as `CLAUDE.md` "The
  source folder has no git history yet" says, after a yes.
- **If it fails:** say Git's message in plain words and ask for a different branch name.
1. Ask what the change is (or use `$ARGUMENTS`), propose a short branch name, and confirm it.
2. `git switch -c <name>` from the current up-to-date branch (offer /pull-latest first if it is behind).
3. Say which branch they are on now.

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
