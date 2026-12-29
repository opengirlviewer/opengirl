"""OpenSuite MCP server.

Exposes the Suite's live menu actions to the person's own Claude Code session as MCP tools over stdio.
API per the MCP "build a server" guide (modelcontextprotocol.io, 2026-07-28 docs, Python): MCPServer, @mcp.tool(),
ToolError, mcp.run(transport="stdio"). Tested 12-13 on mcp 2.3.0 / CPython 3.12 (requirements.txt, hash-pinned):
spawned exactly as .mcp.json does, 13/13 end-to-end checks, stdout carried only JSON-RPC.

Rules:
- NEVER write to stdout (it carries JSON-RPC). No print(); logging goes to stderr. Every child process gets its own
  stdout/stderr FILES and stdin from DEVNULL, so nothing a script prints can reach this stream.
- Tools run only the Suite's own fixed scripts under <suiteRoot>\\tools, with validated arguments. No shell strings,
  no arbitrary commands, no credentials anywhere.
- Long work is a JOB: the start tool returns at once with a job id; suite_job_status reports progress and the result.
"""
import json
import logging
import os
import re
import subprocess
import time
import uuid
from pathlib import Path

from mcp.server import MCPServer
from mcp.server.mcpserver.exceptions import ToolError

logging.basicConfig(level=logging.INFO)
log = logging.getLogger(__name__)

ROOT = Path(__file__).resolve().parents[2]          # <suiteRoot>\tools\mcp\suite_mcp.py
TOOLS = ROOT / "tools"
STATE = ROOT / ".suite"
JOBS_DIR = STATE / "jobs"
CAPTURES = ROOT / "captures"
RUNS = ROOT / "runs"
NO_WINDOW = 0x08000000                              # CREATE_NO_WINDOW for the PowerShell host; viewers open their own
_jobs: dict[str, dict] = {}

mcp = MCPServer("opensuite")


def _gates() -> dict:
    f = STATE / "gates.json"
    try:
        d = json.loads(f.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        d = {}
    d = d if isinstance(d, dict) else {}            # valid JSON of the wrong shape counts as no gates, like garbage
    for k in ("gates", "paths"):
        if not isinstance(d.get(k), dict):
            d[k] = {}
    return d


def _start(kind: str, script: str, args: list[str]) -> dict:
    """Start tools\\<script> with an argv list; output to files under .suite\\jobs\\<id>\\."""
    sp = (TOOLS / script).resolve()
    if TOOLS.resolve() not in sp.parents or sp.suffix.lower() != ".ps1" or not sp.is_file():
        raise ToolError("Refused: not a Suite script: " + script)
    jid = time.strftime("%Y%m%d-%H%M%S") + "-" + uuid.uuid4().hex[:6]
    jd = JOBS_DIR / jid
    jd.mkdir(parents=True, exist_ok=True)
    argv = ["powershell.exe", "-NoProfile", "-ExecutionPolicy", "Bypass", "-File", str(sp)] + args
    with open(jd / "out.txt", "wb") as o, open(jd / "err.txt", "wb") as e:
        p = subprocess.Popen(argv, cwd=str(ROOT), stdin=subprocess.DEVNULL, stdout=o, stderr=e, creationflags=NO_WINDOW)
    job = {"id": jid, "kind": kind, "script": script, "args": args, "pid": p.pid, "started": time.time(), "dir": str(jd)}
    (jd / "job.json").write_text(json.dumps(job, indent=1), encoding="utf-8")
    _jobs[jid] = {"job": job, "proc": p}
    log.info("started job %s: %s %s", jid, script, args)
    return job


def _tail(path: Path, n: int = 12) -> str:
    try:
        return "\n".join(path.read_text(encoding="utf-8", errors="replace").splitlines()[-n:])
    except OSError:
        return ""


@mcp.tool()
async def suite_list_captures() -> str:
    """List the recordings in the Suite's captures folder, newest first, and whether each has its asset bundle.

    A capture without its '<name>.nrpcap.assets' bundle cannot be replayed offline.
    """
    if not CAPTURES.is_dir():
        return "No captures folder yet (record a session first)."
    caps = sorted(CAPTURES.glob("*.nrpcap"), key=lambda p: p.stat().st_mtime, reverse=True)
    if not caps:
        return "No captures yet."
    lines = []
    for c in caps:
        b = Path(str(c) + ".assets")
        lines.append("%s  %.1f MB  bundle=%s" % (c.name, c.stat().st_size / 1048576, "yes" if b.is_dir() else "NO"))
    return "\n".join(lines)


@mcp.tool()
async def suite_replay(capture: str, frame_target: int = 0, pause_at_eof: bool = False, timeout_sec: int = 1800) -> str:
    """Start an offline replay of one capture (no login, no network). Returns a job id; poll suite_job_status.

    Args:
        capture: A capture file name from suite_list_captures (or a full path to a .nrpcap file).
        frame_target: If above 0, deterministic time: plays frame by frame instead of by the clock and stops at
            this frame, so runs are comparable. Frames are not byte-identical between runs; compare against
            two runs of the same build first.
        pause_at_eof: Hold the last frame until the timeout (it then still counts as reaching the end).
        timeout_sec: Hard limit in seconds (30 to 86400); the whole viewer process tree is killed at the limit.
    """
    c = Path(capture)
    if not c.is_absolute():
        c = CAPTURES / capture
    if c.suffix.lower() != ".nrpcap" or not c.is_file():
        raise ToolError("No such capture: " + str(c))
    if not (30 <= timeout_sec <= 86400) or not (0 <= frame_target <= 10_000_000):
        raise ToolError("timeout_sec must be 30..86400 and frame_target 0..10000000")
    exe = _gates().get("paths", {}).get("runtimeExe", "")
    if not exe or not Path(exe).is_file():
        raise ToolError("The pinned OpenGirl runtime is missing; start the Suite once to repair it.")
    out = RUNS / "replay" / (c.stem + "-" + time.strftime("%Y%m%d-%H%M%S"))
    args = ["-Capture", str(c), "-Exe", exe, "-OutDir", str(out), "-TimeoutSec", str(timeout_sec)]
    if frame_target > 0:
        args += ["-FrameTarget", str(frame_target)]
    if pause_at_eof:
        args += ["-PauseAtEof"]
    job = _start("replay", "replay.ps1", args)
    return json.dumps({"job": job["id"], "out_dir": str(out), "summary": str(out / "replay_summary.txt")})


@mcp.tool()
async def suite_run_tests() -> str:
    """Start the test gate on this machine. Returns a job id; poll suite_job_status, then suite_read_results('tests').

    With an OpenGirl checkout and its toolchain this is the full gate (QuickCheck properties, the GUI gate, every other
    suite); the first run builds everything and can take a long time. Without them, the installed Suite runs the
    pinned release's prebuilt properties suite (its summary says mode=prebuilt).
    """
    job = _start("tests", "run_tests.ps1", ["-NoPause"])
    return json.dumps({"job": job["id"], "note": "poll suite_job_status; the verdict line is in the result"})


@mcp.tool()
async def suite_start_recording(venue: str) -> str:
    """Relaunch OpenGirl with the recorder on. The person logs in themselves; nothing is automated.

    A Yes/No box first opens on the PC's own screen; the recording starts only if someone AT THE PC presses Yes
    (no answer in 2 minutes = No, job exit 5). From a phone or another computer, tell the person this before calling.

    Args:
        venue: One word for where the recording happens (letters, digits or a dash; up to 32 characters).
    """
    gates = _gates().get("gates", {})
    if gates.get("record_platform_ok") is False:      # under Wine (start.ps1); the menu's words
        raise ToolError("Recording isn't supported on Linux yet.")
    if not gates.get("record_supported"):
        raise ToolError("Recording is not available in this Suite build yet.")
    if not re.fullmatch(r"[A-Za-z0-9-]{1,32}", venue):
        raise ToolError("venue must be one word: letters, digits or a dash, up to 32 characters")
    exe = _gates().get("paths", {}).get("runtimeExe", "")
    job = _start("record", "record.ps1", ["-Exe", exe, "-Venue", venue])
    return json.dumps({"job": job["id"], "note": "OpenGirl opens; the person logs in and quits normally to finish"})


@mcp.tool()
async def suite_job_status(job: str) -> str:
    """Report a job's state: running, or finished with its exit code and the last lines of its output.

    Args:
        job: The job id a start tool returned.
    """
    if not re.fullmatch(r"[0-9]{8}-[0-9]{6}-[0-9a-f]{6}", job):
        raise ToolError("bad job id")
    jd = JOBS_DIR / job
    if not jd.is_dir():
        raise ToolError("no such job")
    j = _jobs.get(job)
    if j is None:
        return "state=unknown (the MCP server restarted since this job began)\n" + _tail(jd / "out.txt")
    rc = j["proc"].poll()
    state = "running" if rc is None else "finished exit=%d" % rc
    return "state=%s kind=%s\n%s" % (state, j["job"]["kind"], _tail(jd / "out.txt"))


@mcp.tool()
async def suite_read_results(kind: str, run: str = "") -> str:
    """Read a result summary: kind 'replay' (a replay_summary.txt) or 'tests' (a qc_summary.txt; line 1 = the verdict).

    Args:
        kind: 'replay' or 'tests'.
        run: A run folder name under runs\\replay or runs\\tests; empty means the newest.
    """
    if kind not in ("replay", "tests"):
        raise ToolError("kind must be 'replay' or 'tests'")
    base = RUNS / kind
    fname = "replay_summary.txt" if kind == "replay" else "qc_summary.txt"
    dirs = sorted([d for d in base.glob("*") if d.is_dir()], key=lambda d: d.stat().st_mtime, reverse=True) if base.is_dir() else []
    if run:
        if not re.fullmatch(r"[A-Za-z0-9._-]{1,120}", run) or run in (".", ".."):
            raise ToolError("bad run name")
        dirs = [base / run]
    for d in dirs:
        f = d / fname
        if f.is_file():
            return f.read_text(encoding="utf-8", errors="replace")
    return "No %s summary yet." % ("replay" if kind == "replay" else "test")


if __name__ == "__main__":
    JOBS_DIR.mkdir(parents=True, exist_ok=True)
    mcp.run(transport="stdio")
