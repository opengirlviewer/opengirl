# Contributing to OpenGirl

Thanks for helping. OpenGirl is a Second Life viewer written in Haskell, with a C++ Vulkan engine in `engine/`. This
page is how to get a change in. It is short on purpose; the details live in the files it points to.

## Build it

Follow `AGENTS.md` at the repo root: it lists the toolchain (GHC 9.12.2 and cabal for the viewer, the C++ tools for the
engine), how to build, and the rules that keep the viewer from breaking. If your clone is anywhere other than the
path the build files expect, run this once first:

    powershell -NoProfile -ExecutionPolicy Bypass -File tools\clone_setup.ps1

OpenSuite (`suite/`) can do the setup, the build and the tests with you through Claude Code; see `suite/AGENTS.md`.

If a step stops with an error, look the message up in `TROUBLESHOOTING.md`.

## Run the test gate

    powershell -NoProfile -ExecutionPolicy Bypass -File tools\qc_local.ps1

The first run builds everything and takes a while. The verdict is the first line of `qc_summary.txt` in the output
folder: PASS, FAIL or INCOMPLETE. A pull request needs PASS. If your change adds pure logic, add QuickCheck properties
for it; if it adds a selftest, give it a must-fail control (`tools/selftest_registry.txt` explains the format).

## Make the change

- **One change per pull request.** A fix and a refactor are two pull requests. Small ones get read sooner.
- **Features ship on by default.** If you add a switch at all, it turns the feature off (`OPENGIRL_X=0`), never on.
  A feature hidden behind an opt-in flag gets forgotten.
- **Say what you measured.** For anything about speed or memory, give the before and after numbers and how you got
  them. For a bug, say how to make it happen.
- **Clean room.** Write OpenGirl from our own code and public protocol documentation. Do not copy, paraphrase or
  describe the internals of another viewer's source code, in code, comments, commits or messages.
- Engine code (C++) stays in `engine/`; the Haskell tree (`src/`, `app/`) stays Haskell.

## The pull request

Fill in the template GitHub shows you. Keep the description to what changed, why, and how you checked it. If an
issue describes the problem, link it.

## License

By sending a contribution you agree that it is licensed under the GNU Lesser General Public License, version 2.1
(LGPL-2.1), the license of this project. The full text is in `licenses/LGPL-2.1.txt`. Only send code you wrote or have
the right to send under that license, and say where any third-party code came from.

## Problems and security

Bugs and ideas: open an issue with one of the forms. Security problems: do not open an issue; see `SECURITY.md`.
Everyone here follows `CODE_OF_CONDUCT.md`.
