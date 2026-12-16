# OpenSuite: what the buttons do

**The OpenGirl in this Suite is a development build: dev use only, not for everyday play.** To play OpenGirl, get the
normal player build from opengirlviewer.com.

## Start here

- **What it is:** a Windows kit for working on OpenGirl: run the development build, record and replay sessions, run
  the tests, and do all of it with Claude Code. It runs on Windows 10/11 (PowerShell 5.1, which Windows already has).
- **Start it:** double-click `Suite.bat` (or run `Suite.bat -Text` in a console for the same menu as numbered lines).
  It runs `start.ps1`, which sets up what is missing and then opens the menu.
- **What it needs:** `opengirl.lock` (which OpenGirl release it pins; a Suite release comes with one), Git for Windows
  (to make your own checkout), and optionally Python 3.12+ (for the Suite's tools inside Claude Code) and Claude Code
  (for every button except the four direct ones). Building OpenGirl and running the full test gate need the toolchain
  in the OpenGirl checkout's `AGENTS.md` (GHC 9.12.2 and cabal).
- **From a clone of the OpenGirl repo:** this `suite\` folder is the Suite's source, and it runs in place.
  `start.ps1` uses the clone it sits in as your checkout (it never clones a second copy), and copies the Replay
  script and the capture readers (`tools\replay.ps1`, `tools\readers\`) in from it each start: `EXPORT_MANIFEST.txt`
  lists them and where they come from. Never edit those copies; edit the originals in the checkout. It still needs a
  real `opengirl.lock` (which release to pin): `opengirl.lock.example` has placeholders, do not copy it as is.

Four buttons run their scripts directly, because they need no planning: **Run OpenGirl development build** (and Run my
build), **Record**, **Replay** and **Run tests**. Every other button opens **Claude Code** in the terminal at the bottom of the Suite and
runs one ready-made Suite command there, so you see each step it takes and can stop it. This page is what each command
means. The commands live in `.claude/skills/<name>/`. The eight that only read (the capture, frame-timing, selftest,
RenderDoc and checker commands) Claude may also start by itself when you ask for that kind of work, for example from
your phone. The four that change your checkout or push (Connect your fork, Pull, New branch, Push and open a pull
request) are marked `disable-model-invocation: true`: they run only when you press the button or type the name. The
welcome, `/start-here` (the **New here? Ask Claude** button at the top), Claude may also start when you say you are
new; it only says hello and asks, and every change after that asks as usual.

## What "Open Claude Code" starts

Every Claude Code window the Suite opens runs `tools\claude_launch.ps1`, which prints the exact command before it runs
it, for example:

    claude --permission-mode auto --settings <Suite>\tools\claude_session_settings.json --remote-control OpenSuite

- `--permission-mode auto` is Claude Code's **auto mode**: a separate safety check reviews each action before it runs
  and blocks the ones it judges risky, so you get far fewer questions without switching permissions off. It does not
  guarantee safety; Shift+Tab changes the mode in the window. Where auto mode is not available, Claude Code starts in
  Manual mode (asks first). Anthropic's page: https://code.claude.com/docs/en/permission-modes
- The Suite **never** starts Claude Code with permissions switched off (`--dangerously-skip-permissions`).
- `--settings tools\claude_session_settings.json` turns on the Suite's own tool server, `opensuite` (from
  `.mcp.json`), for that window and nothing else. Claude Code still asks once whether you **trust this folder**.
  Started on your own with plain `claude`, Claude Code asks about the tool server too.
- `--remote-control OpenSuite`: see the next section. A Claude Code too old to have it starts without it, and the
  terminal says so.

**The terminal at the bottom** is a plain Windows console that the Suite keeps in its bottom strip
(`tools\dock_terminal.ps1`). The first Claude button starts Claude Code in it; a button pressed while Claude Code is
already running there types its command (`/inspect-capture`, ...) into that same session, and nothing else can be sent
that way. When you close the Suite, an idle terminal closes with it; one that is running Claude Code stays open as a
normal window, so your session is not lost. To get a separate window from the start instead, put
`"docked_terminal": false` in `.suite\settings.json`.

**Logs** (in `.suite\`, on this PC only): `suite.log` is what the menu itself prints, one line per button it starts and
per exit code; `suite_scripts.log` has one line per Claude button (which route, the command line built, the exit code).
Neither holds anything Claude Code shows or anything you type.

## Use it from your phone (Remote Control)

Every Claude Code window the Suite opens can also be reached from the Claude app on your phone (its Code tab) or from
claude.ai/code on another computer. This is Claude Code's own **Remote Control**: Claude and the Suite commands still
run **on this PC**, in this folder, with the `opensuite` tools, your recordings and your own git login; the phone only
shows the session. Nothing is installed on the phone side.
- **Connect:** in the Claude Code window type `/rc`. It shows the session's link and a QR code to scan. The session is
  named `OpenSuite` (or `OpenSuite-<command>` for a command button).
- **Plans:** a paid Claude subscription, signed in with your Claude account; which plans have it is on Anthropic's
  page below. **API keys do not work** (the Suite leaves Remote Control off when `ANTHROPIC_API_KEY` is set). On an
  organization's account, an admin may have to turn Remote Control on first.
- **This PC stays on**, with the Claude Code window open; close the window and the session ends.
- Permission questions show up wherever you are driving from. The rules below still hold, and a yes still has to come
  from you in that session.
- **Recording needs you at the PC.** OpenGirl opens on this PC's screen and you log in there yourself, so a phone
  session cannot start a recording on its own.
- **On by default.** To turn it off, flip the **Remote Control** switch under the Open Claude Code button (in the
  console menu, press R). The setting is kept in `.suite\settings.json`.
- Anthropic's page: https://code.claude.com/docs/en/remote-control

## Record and Replay: what a recording keeps

- **Recordings are sealed to you.** The capture build encrypts the asset bodies in a recording (AES-GCM) with a key
  that Windows protects for the Windows user who recorded it (DPAPI). The recording replays on that machine, for that
  user; copied anywhere else it cannot be opened. The privacy filter (chat, IMs, names) runs on top of that.
- **On Linux under Wine, recording is off.** Wine only imitates Windows' per-user protection, so a recording could not
  be sealed there. The Record button reads "Recording isn't supported on Linux yet", and any command that would record
  says the same. The development build still runs on Linux.

## Commands

| button | command | what Claude does | uses |
|---|---|---|---|
| New here? Ask Claude (top bar) | `/start-here` | welcomes you, says what Claude can change (any part of OpenGirl's code) and why it is safe to try, asks what you'd like to change or learn, offers a few easy first ideas, then makes the change with you, builds it and starts OpenGirl to show it | your checkout, its build tools |
| Inspect a capture | `/inspect-capture` | asks which recording (newest by default), then reports its messages, sizes and a format check | `tools\readers\nrpcap_list.py` |
| Decode objects in a capture | `/decode-capture` | lists the objects, texture animations and lights a recording carries | `tools\readers\` (`nrpcap_*.py`, `texanim\`) |
| Avatar delivery audit | `/avatar-audit` | which avatars and meshes the recording actually delivered, and which never arrived | `tools\readers\nrpcap_avatar_audit.py` |
| Make a test capture | `/make-test-capture` | builds a small synthetic recording into `captures\` for testing the readers; no login | `tools\readers\nrpcap_synth_*.py` |
| Selftests | `/selftests` | runs every subsystem selftest in the registry, each with its must-fail control, and reports PASS / FAIL per test | `tools\selftest_registry.txt` |
| Slow-frame anatomy | `/slow-frames` | takes a replay's frame timings and breaks every slow frame into its phases | `tools\readers\spike_anatomy\` |
| Frame captures (RenderDoc) | `/frame-capture` | pulls textures and material bytes out of a RenderDoc capture you name, without RenderDoc's window | `tools\renderdoc\` |
| Material and skeleton checkers | `/check-materials` | checks material tables and joint traces against their oracles | the material oracle, joint checkers |
| Connect your fork | `/connect-fork` | points your checkout's remote at **your** GitHub fork, using your own `git` / `gh` login | `git`, `gh` |
| Pull | `/pull-latest` | fetches the latest OpenGirl, tells you what changed, and merges only if your tree is clean | `git` |
| New branch | `/new-branch` | asks what the change is, then makes a branch for it | `git` |
| Push and open a pull request | `/push-pr` | shows the diff, runs the tests, then pushes to your fork and opens a pull request, after you say yes | `git`, `gh` |
| Open problems and reports | `/open-problems` | lists the issues labelled open-problem (or good-first) from GitHub's public list, no login; for a report, fills in GitHub's bug or idea form with your build id and newest receipt id and opens it for **you** to check, attach a log and submit. It never posts | `tools\github_issues.py` |

The capture and frame-timing readers (`tools\readers\`, the first four commands above plus Slow-frame anatomy) ship
with the Suite and need no checkout. The other commands use tools from your OpenGirl checkout (`opengirl\`, or the
clone this Suite folder sits in). If you installed the Suite without one, Claude says so and offers to clone the pinned
release first; it clones only after you say yes.

Rules for every command: it never logs in to Second Life for you, never reads, prints or stores a password, token or
key, and never commits, pushes or spends money without your explicit yes **in that session**.

New to saving versions? Claude may offer, once, to save a **checkpoint** on this PC (local git: no account, nothing
leaves the PC) so you can always get back. Say no and it never asks again (`.suite\settings.json`, `vcs_offer`).

**Theme:** pick CaliGirl, CottageGirl or GothGirl at the top of the Suite, next to its name. The Suite remembers it
(`.suite\settings.json`, `theme`); it never changes OpenGirl's own settings.
