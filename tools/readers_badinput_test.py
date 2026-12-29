#!/usr/bin/env python3
"""Bad-input test for the capture and perf readers the Suite ships (EXPORT_MANIFEST.txt). Exit 0 = ALL PASS.

Each reader is given a missing path, an empty file, a file that is not a capture and a truncated capture
(cut from one that tools/nrpcap_synth_richer.py writes). Each must exit nonzero with ONE stderr line that
starts with the reader's name and names the file, and print no Python traceback. A valid input must still
exit 0 with nothing on stderr. The slow-frame reader reads perf CSVs, not captures, so it also gets a CSV
with a header and no frame rows (refused) and a CSV cut mid-row (still read: a cut last row is skipped).

NEGCTRL (built in): a planted reader that crashes with a traceback, and one that exits 1 without naming the
file, are run through the same checks, which must FAIL them. To check older reader copies, put them in a
folder with the same layout (nrpcap_*.py, texanim/, spike_anatomy/) and pass --readers-dir <folder>.

Usage: python tools/readers_badinput_test.py [--readers-dir DIR]
"""
import argparse
import os
import subprocess
import sys
import tempfile

THIS_DIR = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, THIS_DIR)
import nrpcap_avatar_audit_test as audit_fixture  # noqa: E402  (builds a capture the avatar audit accepts)

fails = []


def check(name, cond):
    print(("PASS " if cond else "FAIL ") + name)
    if not cond:
        fails.append(name)


def run(script, args):
    proc = subprocess.run([sys.executable, script] + args, capture_output=True, text=True,
                          errors="replace", timeout=120)
    return proc.returncode, proc.stdout, proc.stderr


def bad_input_ok(tool, rc, err, path):
    """Refused cleanly: nonzero exit, one stderr line, the reader's name first, the file named, no traceback."""
    lines = err.strip().splitlines()
    return (rc != 0 and len(lines) == 1 and "Traceback" not in err
            and lines[0].startswith(tool + ":") and path in lines[0])


TILES = ["sceneMs", "postSceneMs", "meshSnapMs", "gltfSnapMs", "collectMs", "oracleMs", "requestMs",
         "setupMs", "animMs", "palMs", "drawLoopMs", "gpuPhaseMs", "feedBuildMs", "postSubmitMs",
         "hudPassMs", "prePanelsMs", "panelsMs", "imguiMs", "hudMs", "endFrameMs", "postFrameMs"]


def write_perf_csv(path):
    """A small made-up perf CSV: 60 frames from 601, three slow ones, tiles that sum to totalMs."""
    rows = ["# made-up perf trace for the reader test", "frame,totalMs," + ",".join(TILES)]
    for frame in range(601, 661):
        tiles = {t: 0.5 for t in TILES}
        tiles["sceneMs"], tiles["drawLoopMs"] = 5.0 + frame % 3, 6.0
        if frame in (610, 630):
            tiles["drawLoopMs"] = 200.0
        if frame == 650:
            tiles["sceneMs"] = 180.0
        total = sum(tiles.values())
        rows.append(f"{frame},{total:.2f}," + ",".join(f"{tiles[t]:.2f}" for t in TILES))
    with open(path, "w", encoding="utf-8", newline="\n") as handle:
        handle.write("\n".join(rows) + "\n")


def put(path, data):
    with open(path, "wb") as handle:
        handle.write(data if isinstance(data, bytes) else data.encode("utf-8"))


def get(path):
    with open(path, "rb") as handle:
        return handle.read()


def make_inputs(work):
    """-> dict of named input files (all under work)."""
    p = {name: os.path.join(work, name) for name in (
        "missing.nrpcap", "empty.nrpcap", "notes.txt", "synth.nrpcap", "truncated.nrpcap",
        "truncated_header.nrpcap", "audit.nrpcap", "audit_truncated.nrpcap", "perf.csv",
        "perf_header_only.csv", "perf_cut_row.csv")}
    put(p["empty.nrpcap"], b"")
    put(p["notes.txt"], "These are notes, not a capture.\nSecond line.\n" * 4)
    synth = subprocess.run([sys.executable, os.path.join(THIS_DIR, "nrpcap_synth_richer.py"), p["synth.nrpcap"]],
                           capture_output=True, text=True)
    if synth.returncode != 0:
        raise SystemExit(f"readers_badinput_test: nrpcap_synth_richer.py failed: {synth.stderr.strip()}")
    data = get(p["synth.nrpcap"])
    put(p["truncated.nrpcap"], data[:-7])           # cut inside the last record's payload
    put(p["truncated_header.nrpcap"], data[:20])    # cut inside the 32-byte file header
    audit_fixture.write_capture(p["audit.nrpcap"], 100, http="success")
    put(p["audit_truncated.nrpcap"], get(p["audit.nrpcap"])[:-7])
    write_perf_csv(p["perf.csv"])
    text = get(p["perf.csv"])
    put(p["perf_header_only.csv"], b"".join(text.splitlines(keepends=True)[:2]))
    put(p["perf_cut_row.csv"], text[:-5])
    return p


def readers():
    target = f"{audit_fixture.TARGET_UUID}:{audit_fixture.TARGET_LID}"
    # (label, tool name it prints, script, args for a path, the valid input it reads)
    return [
        ("nrpcap_list", "nrpcap_list", "nrpcap_list.py", lambda f: [f], "synth.nrpcap"),
        ("nrpcap_list --records", "nrpcap_list", "nrpcap_list.py", lambda f: [f, "--records"], "synth.nrpcap"),
        ("nrpcap_avatar_audit", "nrpcap_avatar_audit", "nrpcap_avatar_audit.py",
         lambda f: [f, "--checkpoint", "600", "--target", target], "audit.nrpcap"),
        ("nrpcap_giants", "nrpcap_giants", "nrpcap_giants.py", lambda f: [f], "synth.nrpcap"),
        ("nrpcap_missing_roots", "nrpcap_missing_roots", "nrpcap_missing_roots.py", lambda f: [f], "synth.nrpcap"),
        ("capdecode anims", "capdecode", os.path.join("texanim", "capdecode.py"), lambda f: [f, "anims"],
         "synth.nrpcap"),
        ("spike_anatomy", "spike_anatomy", os.path.join("spike_anatomy", "spike_anatomy.py"),
         lambda f: [f"perf={f}"], "perf.csv"),
    ]


BAD = ["missing.nrpcap", "empty.nrpcap", "notes.txt", "truncated.nrpcap", "truncated_header.nrpcap"]


def main():
    ap = argparse.ArgumentParser(description="bad-input test for the shipped readers")
    ap.add_argument("--readers-dir", default=THIS_DIR, help="folder holding the readers (default: this folder)")
    args = ap.parse_args()
    rdir = os.path.abspath(args.readers_dir)
    with tempfile.TemporaryDirectory() as work:
        p = make_inputs(work)
        for label, tool, script, argf, valid in readers():
            path = os.path.join(rdir, script)
            bad = BAD + (["audit_truncated.nrpcap"] if tool == "nrpcap_avatar_audit" else [])
            bad += ["perf_header_only.csv", "synth.nrpcap"] if tool == "spike_anatomy" else []
            for name in bad:
                rc, out, err = run(path, argf(p[name]))
                check(f"{label}: {name} -> exit {rc}, one named stderr line, no traceback",
                      bad_input_ok(tool, rc, err, p[name]))
            rc, out, err = run(path, argf(p[valid]))
            check(f"{label}: valid {valid} -> exit {rc}, output, empty stderr", rc == 0 and out.strip() and not err)
            if tool == "spike_anatomy":
                rc, out, err = run(path, argf(p["perf_cut_row.csv"]))
                check(f"{label}: perf CSV cut mid-row still reads -> exit {rc}", rc == 0 and not err)

        # NEGCTRL: the same checks must fail a reader that crashes, and one that does not name the file.
        crash = os.path.join(work, "crash_reader.py")
        put(crash, "import sys\nopen(sys.argv[1], 'rb')\n")
        rc, out, err = run(crash, [p["missing.nrpcap"]])
        check("NEGCTRL traceback reader caught", not bad_input_ok("crash_reader", rc, err, p["missing.nrpcap"]))
        vague = os.path.join(work, "vague_reader.py")
        put(vague, "import sys\nsys.exit('vague_reader: bad header')\n")
        rc, out, err = run(vague, [p["empty.nrpcap"]])
        check("NEGCTRL unnamed-file reader caught", not bad_input_ok("vague_reader", rc, err, p["empty.nrpcap"]))
    print("ALL PASS" if not fails else f"{len(fails)} FAILED: {fails}")
    return 0 if not fails else 1


if __name__ == "__main__":
    sys.exit(main())
