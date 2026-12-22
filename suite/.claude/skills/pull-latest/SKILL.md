---
description: Bring in the latest OpenGirl and say what changed.
disable-model-invocation: true
---
# /pull-latest
Update the checkout from the official repo.
- **Needs first:** Git, and no changes in `opengirl\` that are still waiting to be committed.
- **No `.git` in `opengirl\`** (OpenSuite Setup installs plain files): link it to GitHub first, as `CLAUDE.md` "The
  source folder has no git history yet" says, after a yes.
- **If it fails:** stop and explain in plain words; never throw away or hide the person's changes to make it work.
1. Run `git status --short` in `opengirl\`. Any line that does not start with `??` = stop and name those files; offer to commit them first
   (their yes, their message). Never stash or discard them, and never merge over them: git refuses to overwrite a
   changed file, but it silently brings back a file they deleted. New files (`??`) may stay: git stops by itself if
   the update has a file of the same name.
2. The remote is `upstream`, or `origin` when there is no `upstream` (a fresh clone has only `origin`; `upstream`
   appears after /connect-fork). Run `git fetch <remote> main:refs/remotes/<remote>/main`, with the branch named: a clone
   the Suite made follows only its release tag, and a plain `git fetch` there brings nothing and looks "up to date".
   Then show the incoming commits (`git log --oneline HEAD..<remote>/main`) and the files they touch.
3. Merge with `git merge --ff-only <remote>/main` only after the person says yes. If they are on no branch ("detached
   HEAD", as in a clone the Suite made), run `git switch -c main` first. If it is not a fast-forward,
   they have commits of their own: say so and offer `git merge <remote>/main`, only after a second yes. On a conflict,
   name the files and ask: solve them together, or `git merge --abort`, which puts everything back as it was.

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
