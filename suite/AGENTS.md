# OpenSuite: what the buttons do

**The OpenGirl in this Suite is a development build: dev use only, not for everyday play.** To play OpenGirl, get the
normal player build from opengirlviewer.com.

## Start here

- **What it is:** a Windows kit for working on OpenGirl: run the development build, record and replay sessions, run
  the tests, and do all of it with Claude Code. It runs on Windows 10/11 (PowerShell 5.1, which Windows already has).
- **Get it:** OpenSuite Setup is on https://github.com/opengirlviewer/releases/releases (the source repository's own
  Releases page is empty), or clone https://github.com/opengirlviewer/opengirl and use its `suite\` folder.
- **Start it:** double-click `Suite.bat` (or run `Suite.bat -Text` in a console for the same menu as numbered lines).
  It runs `start.ps1`, which sets up what is missing and then opens the menu.
- **Installed with OpenSuite Setup:** a newer Setup installs over the same folder: it replaces the Suite's own files
  and asks whether to keep your `opengirl\` folder as it is or to rename it and put the new source in (nothing of
  yours is deleted; silent: kept, `/NEWSOURCE=1` for the rename). What OpenGirl saved in `runtime\` stays: settings,
  chat history, notes, saved logins. **Up to v0.7.3.1 it did not:** those Setups deleted `runtime\` whole on an update
  and on an uninstall; if you run one of them, copy `runtime\` somewhere else first. Uninstalling removes the Suite's
  own files (the kit's files in `runtime\` and `tools\`, `python\`, `qc\`) and the build folders
  `opengirl\dist-newstyle\` and `opengirl\engine\build_clang\`; settings, chats and logins your own builds saved in
  there move to `my-build-saved\` first. It keeps
  `opengirl\`, `captures\`, `runs\`, `.suite\` and what OpenGirl saved in `runtime\`; it asks once whether to delete
  those too. With no questions: `unins000.exe /VERYSILENT` keeps them, `unins000.exe /VERYSILENT /PURGE=1` deletes
  the whole folder.
- **In a clone:** when `opengirl.lock` names a new release, the next start puts it into `runtime\` and takes your
  settings, chat history and saved logins along (the `start.ps1` of v0.7.3.1 and earlier deleted them). Exe files, DLLs and
  shaders of your own that you put into `runtime\` do not come along.
- **What it needs:** a GPU and driver with Vulkan 1.2, `opengirl.lock` (which OpenGirl release it pins; it is in this folder, in a Suite release and in
  a clone alike), an internet connection on a clone's first start (it downloads that release once, about 65 MB),
  20 GB of free disk to record, Git for Windows
  (to make your own checkout), and optionally Python 3.12+ (for the Suite's tools inside Claude Code) and Claude Code
  (for every button except the four direct ones). Building OpenGirl and running the full test gate need the toolchain
  in the OpenGirl checkout's `AGENTS.md` (GHC 9.12.2 and cabal).
- **From a clone of the OpenGirl repo:** this `suite\` folder is the Suite's source, and it runs in place.
  `start.ps1` uses the clone it sits in as your checkout (it never clones a second copy), and copies the Replay
  script and the capture readers (`tools\replay.ps1`, `tools\readers\`) in from it each start: `EXPORT_MANIFEST.txt`
  lists them and where they come from. Never edit those copies; edit the originals in the checkout.
  `opengirl.lock` in this folder pins the latest published release: the first start downloads that release's
  prebuilt OpenGirl into `runtime\` and checks its sha256. **A clone that is ahead of that release still runs the
  older, prebuilt OpenGirl from the Suite's buttons**; the console says which one at each start. Your own changes need
  your own build (the checkout's `AGENTS.md` says how).
  `opengirl.lock.example` only shows the file's shape (placeholders). In the lock, `sha` is the build id of the
  pinned runtime, not a commit of this repo.

Four buttons run their scripts directly, because they need no planning: **Run OpenGirl development build** (and Run my
build), **Record**, **Replay** and **Run tests**. Every other button opens **Claude Code** in the terminal at the bottom of the Suite and
runs one ready-made Suite command there, so you see each step it takes and can stop it. This page is what each command
means. The commands live in `.claude/skills/<name>/`. The nine that only read (the capture, frame-timing, selftest,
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
that way. When you close the Suite, an idle terminal closes with it; if Claude Code is running there, the Suite asks whether to
close the terminal too (the session ends) or keep it open as a normal window (the default, so your session is not
lost; it closes when Claude Code ends). To get a separate window from the start instead, put
`"docked_terminal": false` in `.suite\settings.json`.

**Logs** (in `.suite\`, on this PC only): `suite.log` is what the menu itself prints, one line per button it starts and
per exit code; `suite_scripts.log` has one line per Claude button (which route, the command line built, the exit code).
Neither holds anything Claude Code shows or anything you type.

## Use it from another device (Remote Control)

Every Claude Code window the Suite opens starts with Claude Code's own **Remote Control** on, so the session can be
reached from another device signed in to your Claude account. Claude and the Suite commands still run **on this PC**,
in this folder, with the `opensuite` tools, your recordings and your own git login. Which devices and apps can
connect, and how, is on Anthropic's page below.
- **Connect:** in the Claude Code window type `/rc`. It shows the session's link and a QR code to scan. The session is
  named `OpenSuite` (or `OpenSuite-<command>` for a command button).
- **Plans:** a paid Claude subscription, signed in with your Claude account; which plans have it is on Anthropic's
  page below. **API keys do not work** (the Suite leaves Remote Control off when `ANTHROPIC_API_KEY` is set). On an
  organization's account, an admin may have to turn Remote Control on first.
- **This PC stays on**, with the Claude Code window open; close the window and the session ends.
- Permission questions show up wherever you are driving from. The rules below still hold, and a yes still has to come
  from you in that session.
- **Recording needs you at the PC.** OpenGirl opens on this PC's screen and you log in there yourself, so a remote
  session cannot start a recording on its own.
- **On by default.** To turn it off, flip the **Remote Control** switch under the Open Claude Code button (in the
  console menu, press R). The setting is kept in `.suite\settings.json`.
- Anthropic's page: https://code.claude.com/docs/en/remote-control

## Record and Replay: what a recording keeps

- **Asset files in a recording are sealed to you.** The OpenSuite record build encrypts each downloaded texture, mesh,
  animation, baked avatar texture, sound, material, landmark, clothing item, body part, gesture and environment setting
  before writing it (AES-256-GCM-SIV), and every file in the `.assets` folder, with a key that Windows protects for the
  Windows user who recorded it (DPAPI, kept in `%LOCALAPPDATA%\OpenGirl\capture_seal.key`, or `%LOCALAPPDATA%\Babygirl\`
  on an install from before the rename). On that machine, for that user, the recording replays complete. The rest of
  the recording (what happened, where, on which day, which objects and asset IDs) is not encrypted. Names, the IDs of
  people and of the pictures on an avatar's body (skin, tattoos, painted-on clothes), and the session's access links
  are replaced by stand-ins in it.
- **A recording can show who was there.** Names are replaced, but people can still be recognized by their clothes,
  their skin and the shape of their body. Treat it like a photo of the people around you: keep it for yourself and do
  not post it. An AI that works here never posts, uploads or sends a recording, and does not suggest it.
  `RECORDINGS.md` in this folder says what a recording shows and what is left out.
- **The record build signs in as OpenGirlDev.** That is the name it gives Second Life at login; the normal OpenGirl
  viewer signs in as OpenGirl.
- **Only the record build seals.** A recording made with the development build is not sealed at all, so the Suite's
  Record command refuses any OpenGirl that is not the record build.
- **On another PC, or as another Windows user, it plays without its textures and meshes.** The session itself
  (movement, objects, the sequence of events) still replays, but every sealed asset counts as missing; the replay's
  last line says how many. Fetching those assets again from the grid is a later feature, not in this release.
- **What it protects, and what it does not:** copying a recording to another computer does not hand over the asset
  files; it does list their IDs, and most can be downloaded from Second Life by ID (not the pictures on an avatar's
  body: stand-ins are listed for them). Anyone, or any program, running as your Windows user, and administrators of
  this PC, can open the sealed files. It protects the asset files at rest; it is not DRM, and it does not detect
  tampering. The privacy filter (chat, IMs, names) runs on top of it.
- **In the OpenSuite record build, no key means no recording.** If Windows cannot open or create the key, OpenGirl
  records nothing at all (the badge reads "Recording unavailable (key store)"); it never records assets in the clear
  instead.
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
| Open problems and reports | `/open-problems` | lists the issues labelled open-problem (or good-first) from GitHub's public list, no login; for a report, fills in GitHub's bug or idea form with your build id and opens it for **you** to check and submit (no log there: that page is public). It never posts | `tools\github_issues.py` |

**First time?** With no recording yet, press **Make a test capture**, then **Replay a capture**: no login needed.

**Installed with OpenSuite Setup?** Your `opengirl\` folder has no git history yet. The first time you press Pull, New
branch, Connect your fork or Push, Claude offers to link it to GitHub; that keeps every file as it is.

The capture and frame-timing readers (`tools\readers\`: Inspect, Decode, Avatar audit, Make a test capture and
Slow-frame anatomy) ship
with the Suite and need no checkout. The other commands use tools from your OpenGirl checkout (`opengirl\`, or the
clone this Suite folder sits in). If you installed the Suite without one, Claude says so and offers to clone the pinned
release first; it clones only after you say yes.

Rules for every command: it never logs in to Second Life for you, never reads, prints or stores a password, token or
key, and never commits, pushes or spends money without your explicit yes **in that session**.

New to saving versions? Claude may offer, once, to save a **checkpoint** on this PC (local git: no account, nothing
leaves the PC) so you can always get back. Say no and it never asks again (`.suite\settings.json`, `vcs_offer`).

**Theme:** pick CaliGirl, CottageGirl or GothGirl at the top of the Suite, next to its name. The Suite remembers it
(`.suite\settings.json`, `theme`); it never changes OpenGirl's own settings.
