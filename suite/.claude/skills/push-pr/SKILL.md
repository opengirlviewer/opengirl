---
description: Send the branch to the person's fork and open a pull request, with their own login.
disable-model-invocation: true
---
# /push-pr
Push the current branch and open a pull request.
- **Needs first:** a branch with the person's commits, their own copy on GitHub (**Connect your fork**), and `gh`
  signed in as them.
- **No `.git` in `opengirl\`** (OpenSuite Setup installs plain files): link it to GitHub first, as `CLAUDE.md` "The
  source folder has no git history yet" says, after a yes.
- **If it fails:** show the error and stop; never force a push.
1. Show `git status` and a summary of the diff. Never commit for them unless they ask; never `git add -A`.
2. Run the tests (`suite_run_tests`, or the Suite's own `tools\run_tests.ps1`; the checkout has none) and report the
   verdict line. Do not push a FAIL without the person's explicit yes.
3. After their yes: `git push -u origin <branch>` (never force), then
   `gh pr create --repo <official repo> --head <their user>:<branch> --fill`. Show the PR link.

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
