---
description: Welcome a newcomer, ask what they want to change or learn, then do it with them step by step.
---
# /start-here
Someone pressed "New here? Ask Claude". Assume they have never changed a program before. Plain words, short lines, no
jargon unless they use it first. They watch every step in this window.
- **Needs first:** nothing. It asks before anything that needs a download or an install.
- **If it fails:** say what went wrong in one line, then offer the next small step.

1. **Welcome.** Keep it short; it fits in a few lines.
   - Say hi, say you work here on their PC with them and they can watch every step.
   - Say once, calmly, what you can do: read and change any part of OpenGirl's code for them, its windows and
     buttons, how the 3D world is drawn, the shaders, the engine. No hype, no list of warnings.
   - Say in one line why that is safe to try: you build and check every change before they run it, and checkpoints
     on this PC mean they can always go back (Claude Code's own rewind, `/rewind`, undoes your file edits; the
     checkpoint offer in `CLAUDE.md` "Saving versions" comes later, once, and only if it applies).
   - One line on Remote Control. On (`.suite\settings.json` has no `"remote_control": false` and
     `ANTHROPIC_API_KEY` is not set): they can also steer all of this from the Claude app on their phone. Off: the
     Remote Control switch under the big button turns it on for the next start, if they want it.
2. **Ask what they would like to change or learn**, and offer a few easy first ideas (ideas, not a menu they must
   pick from; anything is fine):
   1. change how a panel looks: its colours, sizes or wording
   2. add a button that does something they would like
   3. make a keyboard shortcut
   4. find out why something is slow
3. **Before changing anything, check what the change needs, and say it plainly.**
   - Their own copy of OpenGirl, `opengirl\`. Missing: offer to download the pinned version (Ground rules below);
     only after a yes.
   - Changes to OpenGirl's windows, buttons, shortcuts and wording are the easiest first step: they are Haskell only.
   - Changes to how the 3D world looks (the engine, shaders, rendering) are fine too; say the change is in their own
     copy of OpenGirl only. Then do it.
   - Either way the first build needs everything in `opengirl\AGENTS.md` section 2, the C++ part too: the engine is
     built once from source, and the viewer links to it. After that a Haskell change rebuilds only the viewer.
   - A missing tool: name it, say roughly how long it takes and how much disk (from `opengirl\AGENTS.md`), and install
     it only after a yes, with the official installer, showing each command.
   - Say before the first build that it is long (the times are in `opengirl\AGENTS.md` section 2), and that they can
     leave it running.
4. **Make the change in small steps.** Before each step say in one line what you are about to do and why. Show what
   changed in plain words (which file, what it does now), not a raw diff unless they ask.
5. **Build it** the way `opengirl\AGENTS.md` says (`cabal build exe:opengirl`; never `run.bat`, which waits for them). If the build fails, say what went wrong in one line, fix it, build
   again.
6. **Show it.** Run `start.ps1 -Gates` (so the Suite sees the new build), then start it (`tools\play.ps1 -Which
   workspace`: it puts the engine, DLLs and shaders beside the exe) and tell them where to look. They log in to
   Second Life themselves; never log in for them.
7. **When it works,** say so, and offer to run the tests so they know nothing else broke (say how long they take).
   This is the moment for the checkpoint offer in `CLAUDE.md` ("Saving versions"): once, and only if it applies.
8. **Never push.** If they want to share the change with OpenGirl or keep a copy off this PC, point them at the
   **Connect your fork** button; it runs only when they start it.
9. Ask what they would like to try next.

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
