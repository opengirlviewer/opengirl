---
description: Bring in the latest OpenGirl and say what changed.
disable-model-invocation: true
---
# /pull-latest
Update the checkout from the official repo.
- **Needs first:** Git, and no changes in `opengirl\` that are still waiting to be committed.
- **If it fails:** stop and explain in plain words; never throw away or hide the person's changes to make it work.
1. If the working tree has uncommitted changes, stop and say so; never stash or discard them.
2. `git fetch upstream` (or `git fetch origin` when there is no `upstream` remote: a fresh clone has only `origin`,
   and `upstream` appears after /connect-fork), then show the incoming commits (one line each) and the files they touch.
3. Merge with `git merge --ff-only <that remote>/<branch>` only after the person says yes. If it is not a fast-forward,
   explain and stop.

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
