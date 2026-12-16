---
description: Check which avatars and meshes a recording actually delivered.
argument-hint: [capture file]
---
# /avatar-audit
Audit avatar delivery in one recording.
- **Needs first:** a recording (`*.nrpcap`) in `captures\` and Python 3.12 or newer (an installed Suite has its
  own: `python\python.exe`). No recording yet? Press **Record a session** first.
- **If it fails:** show the error the audit printed, then stop and ask which recording or avatars to try.
1. Pick the recording as in /inspect-capture.
2. Run `tools\readers\nrpcap_avatar_audit.py` (ships with the Suite) on it. It audits the avatars you name:
   - `--checkpoint <frame>` is required: use the recording's last frame (`tools\readers\nrpcap_list.py <file> --summary`
     prints the frame range) unless the person names an earlier moment.
   - Targets: one `--target UUID:LID` per avatar. To find them, write a short script that imports
     `nrpcap_avatar_audit` from `tools\readers\` and walks `iter_capture` -> `decode_packet` -> `parse_full_objects` /
     `parse_compressed_objects`, keeping objects with `pcode == 47` (avatars). Show the list as stand-in names and
     audit all of them unless the person picks some. Exit 1 with "no targets selected" means none were given.
   If `tools\readers\` is missing (a Suite run straight from an OpenGirl clone), use the same file from the OpenGirl
   checkout instead: `EXPORT_MANIFEST.txt` names where each reader comes from (for example `tools\nrpcap_list.py`).
3. Report: avatars seen, how many had their appearance and meshes delivered, and which never arrived. Avatars appear
   under stand-in names ("Avatar P0003"); keep them that way.

## Ground rules (every Suite command)
- Work from the Suite folder. This command needs no OpenGirl checkout: its readers ship in `tools\readers\`. If one is
  missing there, say so and stop; do not clone for it.
- Before running a script, read its header or `--help` for its arguments. Show the command you are about to run.
- Never log in to Second Life, never read, print or store a password, token or key, and never commit, push or spend
  money without the person's explicit yes in this session.
- Recordings are private to the person who made them: report counts, sizes and names of things, never chat or IM text.
- Measure, then claim: say what the tool printed, with its numbers; if a step fails, show the error and stop.
