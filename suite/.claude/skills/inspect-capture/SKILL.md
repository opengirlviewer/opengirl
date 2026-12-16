---
description: Summarise a recording: its messages, sizes and a format check.
argument-hint: [capture file]
---
# /inspect-capture
Summarise one recording (`*.nrpcap`).
- **Needs first:** a recording (`*.nrpcap`) in `captures\` (`/make-test-capture` makes a test one) and Python 3.12 or
  newer (an installed Suite has its own: `python\python.exe`).
- **If it fails:** show the error the lister printed and say which file it read, then stop.
1. Pick the recording: `$ARGUMENTS` if given, else the newest in `captures\` (the `suite_list_captures` tool lists
   them). Say which one you picked.
2. Run the capture lister, `tools\readers\nrpcap_list.py` (ships with the Suite), on it.
   If `tools\readers\` is missing (a Suite run straight from an OpenGirl clone), use the same file from the OpenGirl
   checkout instead: `EXPORT_MANIFEST.txt` names where each reader comes from (for example `tools\nrpcap_list.py`).
3. Report: duration, total size, message counts by type (top 10), whether its `.assets` bundle is present, and the
   format check's verdict.

## Ground rules (every Suite command)
- Work from the Suite folder. This command needs no OpenGirl checkout: its readers ship in `tools\readers\`. If one is
  missing there, say so and stop; do not clone for it.
- Before running a script, read its header or `--help` for its arguments. Show the command you are about to run.
- Never log in to Second Life, never read, print or store a password, token or key, and never commit, push or spend
  money without the person's explicit yes in this session.
- Recordings are private to the person who made them: report counts, sizes and names of things, never chat or IM text.
- Measure, then claim: say what the tool printed, with its numbers; if a step fails, show the error and stop.
