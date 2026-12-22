---
description: Build a small synthetic recording for testing the readers.
argument-hint: [name]
---
# /make-test-capture
Make a synthetic recording: no login, no network, no real person in it.
- **Needs first:** Python 3.12 or newer (an installed Suite has its own: `python\python.exe`). No login, no network
  and no recording are needed.
- **If it fails:** show the error the synthesiser printed and stop.
1. Use the synthesiser that ships with the Suite, `tools\readers\nrpcap_synth_richer.py` (its tests are
   `nrpcap_synth_test.py` in the same folder).
   If `tools\readers\` is missing (a Suite run straight from an OpenGirl clone), use the same file from the OpenGirl
   checkout instead: `EXPORT_MANIFEST.txt` names where each reader comes from (for example `tools\nrpcap_list.py`).
2. Write it to `captures\synthetic-<name or date>.nrpcap`. Never overwrite an existing file.
3. Run /inspect-capture's lister on the result and report that it reads back cleanly.
4. Say what it is for: the lister and the decoders, and a first try of **Replay a capture** (it plays in a few
   seconds and the picture stays empty: there is no world in it). The avatar audit parses packets strictly and refuses this file
   ("appended ACK list overlaps packet header"); its own test, `nrpcap_avatar_audit_test.py`, builds a capture it accepts.

## Ground rules (every Suite command)
- Work from the Suite folder. This command needs no OpenGirl checkout: its readers ship in `tools\readers\`. If one is
  missing there, say so and stop; do not clone for it.
- Before running a script, read its header or `--help` for its arguments. Show the command you are about to run.
- Never log in to Second Life, never read, print or store a password, token or key, and never commit, push or spend
  money without the person's explicit yes in this session.
- Recordings are private to the person who made them: report counts, sizes and names of things, never chat or IM text.
- Measure, then claim: say what the tool printed, with its numbers; if a step fails, show the error and stop.
