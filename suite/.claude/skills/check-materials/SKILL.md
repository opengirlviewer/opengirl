---
description: Check material tables and joint traces against their oracles.
---
# /check-materials
Run the material and skeleton checkers.
- **Needs first:** a built copy of OpenGirl (`opengirl\`). A first build takes a while, so ask before starting one.
- **If it fails:** report the first checker that failed and its first entry that differs, then stop.
1. They need a built checkout; ask before a first build.
2. The material oracle's steps are in `opengirl\engine\tests\material_oracle\README.md`; the joint checks are the
   `joint_*_control.cpp` programs in that folder (each one is its check's must-fail control). That README was
   written for our build machines: if a step names a script that is not in the checkout, or a machine-specific path
   or toolchain this PC does not have, say which step and stop: do not guess a replacement.
3. Report PASS / FAIL per checker, and for each FAIL the first differing entry.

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
