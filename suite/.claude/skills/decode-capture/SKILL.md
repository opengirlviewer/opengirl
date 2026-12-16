---
description: List the objects, texture animations and lights a recording carries.
argument-hint: [capture file]
---
# /decode-capture
List what a recording carries in its scene.
- **Needs first:** a recording (`*.nrpcap`) in `captures\` (`/make-test-capture` makes a test one) and Python 3.12 or
  newer (an installed Suite has its own: `python\python.exe`).
- **If it fails:** show the error the reader printed and stop; never guess what a recording holds.
1. Pick the recording as in /inspect-capture (`$ARGUMENTS`, else the newest in `captures\`).
2. Use the capture readers that ship with the Suite: `tools\readers\` (`nrpcap_*.py`) and the texture-animation
   readers in `tools\readers\texanim\`.
   If `tools\readers\` is missing (a Suite run straight from an OpenGirl clone), use the same file from the OpenGirl
   checkout instead: `EXPORT_MANIFEST.txt` names where each reader comes from (for example `tools\nrpcap_list.py`).
3. Report counts and short tables: objects (by kind), texture animations, lights. Offer the full lists as files in
   `runs\decode\<recording name>\` rather than pasting thousands of lines.

## Ground rules (every Suite command)
- Work from the Suite folder. This command needs no OpenGirl checkout: its readers ship in `tools\readers\`. If one is
  missing there, say so and stop; do not clone for it.
- Before running a script, read its header or `--help` for its arguments. Show the command you are about to run.
- Never log in to Second Life, never read, print or store a password, token or key, and never commit, push or spend
  money without the person's explicit yes in this session.
- Recordings are private to the person who made them: report counts, sizes and names of things, never chat or IM text.
- Measure, then claim: say what the tool printed, with its numbers; if a step fails, show the error and stop.
