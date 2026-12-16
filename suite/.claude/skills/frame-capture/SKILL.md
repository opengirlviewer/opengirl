---
description: Pull textures and material bytes out of a RenderDoc capture.
argument-hint: <capture.rdc>
---
# /frame-capture
Extract data from a RenderDoc capture (`.rdc`) without RenderDoc's window.
- **Needs first:** a RenderDoc capture file (`.rdc`) and RenderDoc installed on this PC.
- **If it fails:** say what is missing (the file, RenderDoc, or its Python module) and stop.
1. The person names the `.rdc` file (`$ARGUMENTS`). RenderDoc itself must be installed; if its Python module is not
   found, say what to install and stop.
2. Use the extractors in `opengirl\tools\renderdoc\` (read the README there first).
3. Write the output under `runs\renderdoc\<capture name>\` and report what was extracted.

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
