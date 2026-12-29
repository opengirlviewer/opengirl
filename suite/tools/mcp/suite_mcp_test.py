#!/usr/bin/env python3
"""Selftest for suite_mcp.py. No network, no PowerShell, no `mcp` package needed. Exit 0 = ALL PASS.

The MCP SDK is stubbed in sys.modules before the import, subprocess is replaced by a recorder (nothing is started),
and ROOT points at a temp Suite tree, so this runs on any OS with plain Python.
POS: tools do what their docstrings say on fixture folders. NEG: bad paths, names and gate states are refused.
NEGCTRL: a copy of suite_mcp.py with the script path guard removed is loaded by the SAME guard checks, which must fail.

  python3 suite_mcp_test.py                  # all checks + the built-in NEGCTRL
  python3 suite_mcp_test.py --module X.py    # run the checks against another copy (a mutant must exit 1)
"""
import asyncio, importlib.util, json, logging, os, shutil, subprocess, sys, tempfile, time, types
from pathlib import Path

HERE = Path(__file__).resolve().parent
REAL = HERE / "suite_mcp.py"


class ToolError(Exception):
    pass


class _Server:
    def __init__(self, name):
        self.name = name
        self.tools = []

    def tool(self):
        def deco(fn):
            self.tools.append(fn.__name__)
            return fn
        return deco

    def run(self, transport=""):
        raise RuntimeError("the test never runs the server")


def _stub_mcp():
    pkg = types.ModuleType("mcp"); srv = types.ModuleType("mcp.server")
    ms = types.ModuleType("mcp.server.mcpserver"); exc = types.ModuleType("mcp.server.mcpserver.exceptions")
    srv.MCPServer = _Server; exc.ToolError = ToolError
    pkg.server = srv; srv.mcpserver = ms; ms.exceptions = exc
    sys.modules.update({"mcp": pkg, "mcp.server": srv, "mcp.server.mcpserver": ms,
                        "mcp.server.mcpserver.exceptions": exc})


class FakePopen:
    calls = []

    def __init__(self, argv, **kw):
        FakePopen.calls.append((argv, kw))
        self.pid = 4242
        self.rc = None

    def poll(self):
        return self.rc


def load(path, root):
    """Import a copy of suite_mcp.py with the SDK stubbed and every folder pointed at `root`."""
    _stub_mcp()
    name = "suite_mcp_under_test_%d" % time.monotonic_ns()
    spec = importlib.util.spec_from_file_location(name, str(path))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    mod.ROOT = root; mod.TOOLS = root / "tools"; mod.STATE = root / ".suite"; mod.JOBS_DIR = mod.STATE / "jobs"
    mod.CAPTURES = root / "captures"; mod.RUNS = root / "runs"; mod._jobs.clear()
    mod.subprocess = types.SimpleNamespace(Popen=FakePopen, DEVNULL=subprocess.DEVNULL)
    mod.log.setLevel(logging.WARNING)
    return mod


def make_tree(d):
    root = Path(d) / "suite"
    for p in ["tools/mcp", ".suite", "captures", "runs/replay", "runs/tests"]:
        (root / p).mkdir(parents=True, exist_ok=True)
    for s in ["replay.ps1", "record.ps1", "run_tests.ps1", "mcp/inner.ps1"]:
        (root / "tools" / s).write_text("# fake\n")
    (root / "tools" / "notes.txt").write_text("not a script\n")
    (root / "tools" / "folder.ps1").mkdir()
    (root / "start.ps1").write_text("# fake, outside tools\n")
    (root / "captures" / "g.nrpcap").write_bytes(b"fake")
    outside = Path(d) / "outside.ps1"; outside.write_text("# fake, outside the Suite\n")
    return root, outside


def refused(fn, *a, **kw):
    """(True, message) if fn raised the stubbed ToolError, else (False, result or other error)."""
    try:
        r = fn(*a, **kw)
        if asyncio.iscoroutine(r):
            r = asyncio.run(r)
        return False, r
    except ToolError as e:
        return True, str(e)
    except Exception as e:                       # any other exception is NOT a clean refusal
        return False, "%s: %s" % (type(e).__name__, e)


def run(fn, *a, **kw):
    return asyncio.run(fn(*a, **kw))


def guard_checks(mod, root, outside, check):
    """The script path guard in _start. These are the checks the NEGCTRL mutant must fail."""
    FakePopen.calls.clear()
    for script, why in [("../start.ps1", "../ out of tools"), ("mcp/../../start.ps1", "../ through a subfolder"),
                        (str(outside), "absolute path outside the Suite"), ("notes.txt", "not a .ps1"),
                        ("nothere.ps1", "missing script"), ("folder.ps1", "a folder named .ps1")]:
        ok, msg = refused(mod._start, "t", script, [])
        check("path guard refuses %s (%s)" % (script if not os.path.isabs(script) else "<abs>", why),
              ok and msg.startswith("Refused: not a Suite script"))
    check("path guard: nothing was started for refused scripts", FakePopen.calls == [])
    if hasattr(os, "symlink"):
        link = root / "tools" / "sneaky.ps1"
        try:
            link.symlink_to(outside)
        except OSError:
            print("SKIP symlink check (symlinks not allowed here)")
        else:
            ok, _ = refused(mod._start, "t", "sneaky.ps1", [])
            check("path guard refuses a symlink in tools/ that points outside", ok)
            link.unlink()


def all_checks(mod, root, outside, check):
    guard_checks(mod, root, outside, check)

    # _start positive: argv list, no shell, output to files, job.json written.
    FakePopen.calls.clear()
    job = mod._start("t", "replay.ps1", ["-X", "a b"])
    argv, kw = FakePopen.calls[-1]
    check("_start runs tools/replay.ps1 by argv list", argv[:5] == ["powershell.exe", "-NoProfile", "-ExecutionPolicy",
          "Bypass", "-File"] and Path(argv[5]) == (root / "tools" / "replay.ps1").resolve() and argv[6:] == ["-X", "a b"])
    check("_start: no shell, stdin DEVNULL, cwd = ROOT", "shell" not in kw and kw.get("stdin") == subprocess.DEVNULL
          and kw.get("cwd") == str(root))
    jd = Path(job["dir"])
    check("_start writes job.json + out/err files", (jd / "job.json").is_file() and (jd / "out.txt").is_file()
          and (jd / "err.txt").is_file() and json.loads((jd / "job.json").read_text())["script"] == "replay.ps1")
    check("_start accepts a script in a tools/ subfolder", not refused(mod._start, "t", "mcp/inner.ps1", [])[0])

    # _gates: missing, garbled, wrong shape -> the empty default, never an exception.
    g = root / ".suite" / "gates.json"
    if g.exists():
        g.unlink()
    check("_gates: missing file -> empty gates/paths", mod._gates() == {"gates": {}, "paths": {}})
    for label, data in [("not JSON", b"{not json"), ("empty", b""), ("bad UTF-8", b"\xff\xfe{\x00")]:
        g.write_bytes(data)
        check("_gates: %s -> empty gates/paths" % label, mod._gates() == {"gates": {}, "paths": {}})
    for label, text in [("a JSON list", "[1, 2]"), ("a JSON string", '"x"'), ("gates: null", '{"gates": null}'),
                        ("paths: a list", '{"gates": {}, "paths": []}')]:
        g.write_text(text)
        ok, msg = refused(mod.suite_start_recording, "home")
        check("recording with gates.json = %s -> clean refusal, not a crash" % label, ok)
        ok, msg = refused(mod.suite_replay, "g.nrpcap")
        check("replay with gates.json = %s -> clean refusal, not a crash" % label, ok)

    # suite_start_recording refusals and the happy path.
    def gates(**kw):
        g.write_text(json.dumps({"gates": kw, "paths": {"runtimeExe": str(root / "rt.exe")}}))
    gates(record_platform_ok=False, record_supported=True)
    ok, msg = refused(mod.suite_start_recording, "home")
    check("recording refused when record_platform_ok is false", ok and "Linux" in msg)
    gates(record_platform_ok=True)
    ok, msg = refused(mod.suite_start_recording, "home")
    check("recording refused when record_supported is missing", ok and "not available" in msg)
    gates(record_platform_ok=True, record_supported=False)
    check("recording refused when record_supported is false", refused(mod.suite_start_recording, "home")[0])
    gates(record_platform_ok=True, record_supported=True)
    for v in ["", "two words", "a/b", "x" * 33, "../x", "é"]:
        check("recording refuses venue %r" % v, refused(mod.suite_start_recording, v)[0])
    FakePopen.calls.clear()
    out = json.loads(run(mod.suite_start_recording, "Club-7"))
    check("recording starts record.ps1 with -Exe and -Venue", FakePopen.calls[-1][0][-4:] == [
          "-Exe", str(root / "rt.exe"), "-Venue", "Club-7"] and FakePopen.calls[-1][0][5].endswith("record.ps1")
          and "job" in out)

    # suite_job_status
    for bad in ["", "x", "../20261214-101010-abcdef", "20261214-101010-ABCDEF"]:
        ok, msg = refused(mod.suite_job_status, bad)
        check("job status refuses bad id %r" % bad, ok and msg == "bad job id")
    ok, msg = refused(mod.suite_job_status, "20000101-000000-000000")
    check("job status: unknown job -> 'no such job'", ok and msg == "no such job")
    jid = out["job"]
    (Path(mod.JOBS_DIR) / jid / "out.txt").write_text("\n".join("line %d" % i for i in range(20)))
    s = run(mod.suite_job_status, jid)
    check("job status: running + last 12 lines", s.startswith("state=running kind=record") and "line 19" in s
          and "line 7" not in s and "line 8" in s)
    mod._jobs[jid]["proc"].rc = 3
    check("job status: finished exit code", run(mod.suite_job_status, jid).startswith("state=finished exit=3"))
    mod._jobs.clear()
    check("job status: job from before a restart -> state=unknown",
          run(mod.suite_job_status, jid).startswith("state=unknown"))

    # suite_list_captures on fixture folders.
    cap = root / "captures"
    shutil.rmtree(cap)
    check("captures: no folder", run(mod.suite_list_captures).startswith("No captures folder"))
    cap.mkdir()
    check("captures: empty folder", run(mod.suite_list_captures) == "No captures yet.")
    (cap / "old.nrpcap").write_bytes(b"\0" * 1048576); os.utime(cap / "old.nrpcap", (1e9, 1e9))
    (cap / "new.nrpcap").write_bytes(b"\0" * 10); (cap / "new.nrpcap.assets").mkdir()
    (cap / "readme.txt").write_text("x")
    lines = run(mod.suite_list_captures).splitlines()
    check("captures: newest first, only .nrpcap", [l.split()[0] for l in lines] == ["new.nrpcap", "old.nrpcap"])
    check("captures: bundle yes/NO and size", lines[0].endswith("bundle=yes") and lines[1].endswith("bundle=NO")
          and "1.0 MB" in lines[1])

    # suite_read_results on fixture folders.
    check("results: bad kind refused", refused(mod.suite_read_results, "other")[0])
    check("results: none yet (tests)", run(mod.suite_read_results, "tests") == "No test summary yet.")
    for name, t, txt in [("a", 1e9, "OLD"), ("b", 2e9, "NEW")]:
        d = root / "runs" / "tests" / name; d.mkdir(); (d / "qc_summary.txt").write_text(txt)
        os.utime(d, (t, t))
    (root / "runs" / "tests" / "c-empty").mkdir()
    check("results: newest run that has a summary", run(mod.suite_read_results, "tests") == "NEW")
    check("results: named run", run(mod.suite_read_results, "tests", "a") == "OLD")
    check("results: named run without a summary", run(mod.suite_read_results, "tests", "c-empty") == "No test summary yet.")
    (root / "runs" / "secret.txt").write_text("SECRET")
    (root / "runs" / "replay" / "r1").mkdir(); (root / "runs" / "replay" / "r1" / "replay_summary.txt").write_text("R")
    check("results: replay kind reads replay_summary.txt", run(mod.suite_read_results, "replay") == "R")
    for bad in ["..", ".", "../tests", "a/b", "a\\b", "", "x" * 121]:
        if bad == "":
            continue                                   # empty = newest, not a name
        ok, msg = refused(mod.suite_read_results, "tests", bad)
        check("results: run name %r refused as 'bad run name'" % (bad[:12] + ("..." if len(bad) > 12 else "")),
              ok and msg == "bad run name")

    # suite_replay refusals.
    check("replay: missing capture refused", refused(mod.suite_replay, "nope.nrpcap")[0])
    check("replay: non-.nrpcap refused", refused(mod.suite_replay, "readme.txt")[0])
    gates()
    check("replay: runtime missing refused", "runtime is missing" in refused(mod.suite_replay, "new.nrpcap")[1])
    (root / "rt.exe").write_text("fake")
    check("replay: timeout out of range refused", refused(mod.suite_replay, "new.nrpcap", 0, False, 5)[0])
    FakePopen.calls.clear()
    r = json.loads(run(mod.suite_replay, "new.nrpcap", 300, True, 60))
    a = FakePopen.calls[-1][0]
    check("replay: starts replay.ps1 with capture, exe, frame target, pause", a[5].endswith("replay.ps1")
          and a[a.index("-Capture") + 1] == str(cap / "new.nrpcap") and a[a.index("-FrameTarget") + 1] == "300"
          and "-PauseAtEof" in a and r["summary"].endswith("replay_summary.txt"))

    # The server registers exactly the six tools.
    check("server registers 6 suite_* tools", sorted(mod.mcp.tools) == sorted([
          "suite_list_captures", "suite_replay", "suite_run_tests", "suite_start_recording", "suite_job_status",
          "suite_read_results"]))


def run_all(path):
    fails = []

    def check(name, cond):
        print(("PASS " if cond else "FAIL ") + name)
        if not cond:
            fails.append(name)
    with tempfile.TemporaryDirectory() as d:
        root, outside = make_tree(d)
        mod = load(path, root)
        all_checks(mod, root, outside, check)
    return fails


def negctrl():
    """Copy suite_mcp.py with the path guard reduced to an is_file test; the guard checks must fail on it."""
    src = REAL.read_text(encoding="utf-8")
    guard = "if TOOLS.resolve() not in sp.parents or sp.suffix.lower() != \".ps1\" or not sp.is_file():"
    if src.count(guard) != 1:
        return False, "guard line not found once in suite_mcp.py (update the NEGCTRL)"
    with tempfile.TemporaryDirectory() as d:
        mutant = Path(d) / "suite_mcp_noguard.py"
        mutant.write_text(src.replace(guard, "if not sp.is_file():"), encoding="utf-8")
        fails = []
        root, outside = make_tree(d)
        mod = load(mutant, root)
        print("--- NEGCTRL: the guard checks on a copy without the path guard (FAILs expected) ---")
        guard_checks(mod, root, outside, lambda n, c: (print(("pass " if c else "fail ") + n), fails.append(n) if not c else None))
        print("--- end NEGCTRL ---")
    return len(fails) >= 3, "%d guard checks failed on the mutant" % len(fails)


def main(argv):
    if len(argv) == 2 and argv[0] == "--module":
        fails = run_all(Path(argv[1]).resolve())
        print("ALL PASS" if not fails else "%d FAILED: %s" % (len(fails), fails))
        return 0 if not fails else 1
    fails = run_all(REAL)
    caught, why = negctrl()
    print(("PASS " if caught else "FAIL ") + "NEGCTRL path guard removed is caught (" + why + ")")
    if not caught:
        fails.append("NEGCTRL")
    print("ALL PASS" if not fails else "%d FAILED: %s" % (len(fails), fails))
    return 0 if not fails else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
