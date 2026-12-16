---
description: Run every subsystem selftest, each with its must-fail control.
---
# /selftests
Run the selftests listed in `opengirl\tools\selftest_registry.txt`.
- **Needs first:** a built copy of OpenGirl (`opengirl\`). A first build takes a while, so ask before starting one.
- **If it fails:** report which selftest failed (or whose must-fail control passed), then stop.
1. They need a built checkout. If it is not built, say how long a first build takes and ask before building.
2. Run each selftest, then its must-fail control: a selftest only counts as PASS when its control FAILS.
3. Report one line per selftest (PASS / FAIL / control did not fail) and the totals. Write the table to
   `runs\selftests\<date>\summary.txt`.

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
