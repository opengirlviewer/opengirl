#!/usr/bin/env python3
"""
nrpcap_synth_test.py — Synthetic round-trip test for the .nrpcap format.

Writes a known-good capture file matching format spec v1, then runs
nrpcap_list.py against it and validates the output. Verifies the
format-spec contract independently of the Haskell writer (which can be
tested separately when the viewer runs live).

Usage:  python tools/nrpcap_synth_test.py

Exit code 0 = pass, 1 = fail. Cleans up its own temp files.
"""

import os
import struct
import subprocess
import sys
import tempfile

MAGIC = b"NRPCAP\x00\x00"
IDX_MAGIC = b"NRPIDX\x00\x00"

THIS_DIR = os.path.dirname(os.path.abspath(__file__))
LIST_TOOL = os.path.join(THIS_DIR, "nrpcap_list.py")


def write_synth(path):
    """Produce a tiny capture with one record per stream + 2 frame markers."""
    body_parts = []

    # Frame marker: frame=10 wall=1_000_000 ns
    body_parts.append(struct.pack("<BBIQ", 0xFF, 0, 10, 1_000_000))

    # UDP_RECV: tag=0, seq=1, wall=2_000_000 ns, hdrlen=0, payload="hello"
    payload = b"hello-udp"
    body_parts.append(
        struct.pack("<BIQH", 0x00, 1, 2_000_000, 0)
        + struct.pack("<I", len(payload))
        + payload
    )

    # HTTP_REQ: tag=2, seq=1, wall=3_000_000, sub-header (method + reqId + url),
    # payload empty (GET).
    url = b"http://example.com/mesh?id=abc"
    sub_hdr = struct.pack("<BIH", 0, 42, len(url)) + url
    body_parts.append(
        struct.pack("<BIQH", 0x02, 1, 3_000_000, len(sub_hdr))
        + sub_hdr
        + struct.pack("<I", 0)
    )

    # HTTP_RESP: tag=3, seq=1, wall=4_500_000, status=200, reqId=42,
    # ctype="application/octet-stream", payload="meshbody"
    ctype = b"application/octet-stream"
    sub_hdr = struct.pack("<HIH", 200, 42, len(ctype)) + ctype
    payload = b"meshbody"
    body_parts.append(
        struct.pack("<BIQH", 0x03, 1, 4_500_000, len(sub_hdr))
        + sub_hdr
        + struct.pack("<I", len(payload))
        + payload
    )

    # EQG_EVENT: tag=4, seq=1, wall=5_000_000, msgName="TeleportFinish",
    # payload (synth LLSD body bytes; contents irrelevant for inspector test)
    msg = b"TeleportFinish"
    sub_hdr = struct.pack("<H", len(msg)) + msg
    payload = b"<llsd>fake</llsd>"
    body_parts.append(
        struct.pack("<BIQH", 0x04, 1, 5_000_000, len(sub_hdr))
        + sub_hdr
        + struct.pack("<I", len(payload))
        + payload
    )

    # Frame marker: frame=11 wall=6_000_000 ns
    body_parts.append(struct.pack("<BBIQ", 0xFF, 0, 11, 6_000_000))

    # File header
    file_header = (
        MAGIC
        + struct.pack("<I", 1)            # version
        + struct.pack("<Q", 1_700_000_000_000_000_000)  # start_ns
        + struct.pack("<I", 0)            # circuit_flags
        + b"\x00" * 8                     # reserved
    )
    assert len(file_header) == 32

    body = b"".join(body_parts)
    with open(path, "wb") as f:
        f.write(file_header)
        f.write(body)

    # Sidecar idx — entries for the two frame markers
    # Frame 10 is the FIRST record after header (at offset 32).
    # Frame 11 is the LAST record; offset = 32 + sum-of-sizes-up-to-it.
    # Compute deterministically:
    offset_frame10 = 32  # right after header
    # body_parts[0] = 12B (frame marker)
    # body_parts[1] = 1+4+8+2 + 4 + len(b"hello-udp") = 19 + 9 = 28
    # body_parts[2] = 1+4+8+2 + (1+4+2+30) + 4 + 0 = 15 + 37 + 4 = 56
    # body_parts[3] = 1+4+8+2 + (2+4+2+24) + 4 + 8 = 15 + 32 + 12 = 59
    # body_parts[4] = 1+4+8+2 + (2+14) + 4 + 17 = 15 + 16 + 21 = 52
    # body_parts[5] = 12 (frame marker)
    sizes = [len(p) for p in body_parts]
    assert sizes == [14, 28, 56, 59, 52, 14], f"got {sizes}"
    offset_frame11 = 32 + sum(sizes[:5])  # 32 + 14+28+56+59+52 = 241

    idx_path = path + ".idx"
    with open(idx_path, "wb") as f:
        f.write(IDX_MAGIC + struct.pack("<II", 1, 0))  # 16-byte header
        f.write(struct.pack("<IIQ", 10, 0, offset_frame10))
        f.write(struct.pack("<IIQ", 11, 0, offset_frame11))


def run_list(path, mode):
    """Run inspector and return (returncode, stdout, stderr)."""
    proc = subprocess.run(
        [sys.executable, LIST_TOOL, path] + ([mode] if mode else []),
        capture_output=True,
        text=True,
    )
    return proc.returncode, proc.stdout, proc.stderr


def assert_in(needle, haystack, what):
    if needle not in haystack:
        print(f"FAIL: expected {needle!r} in {what} output", file=sys.stderr)
        print(f"--- {what} stdout ---", file=sys.stderr)
        print(haystack, file=sys.stderr)
        sys.exit(1)


def main():
    with tempfile.TemporaryDirectory() as td:
        path = os.path.join(td, "synth.nrpcap")
        write_synth(path)

        # Summary mode
        rc, out, err = run_list(path, "--summary")
        if rc != 0:
            print(f"FAIL: --summary exit code {rc}", file=sys.stderr)
            print(err, file=sys.stderr)
            sys.exit(1)
        assert_in("format version : 1", out, "--summary")
        assert_in("FRAME", out, "--summary")
        assert_in("UDP_RECV", out, "--summary")
        assert_in("HTTP_REQ", out, "--summary")
        assert_in("HTTP_RESP", out, "--summary")
        assert_in("EQG_EVENT", out, "--summary")
        assert_in("synth.nrpcap.idx", out, "--summary")
        assert_in("2 frame entries", out, "--summary")

        # Records mode
        rc, out, err = run_list(path, "--records")
        if rc != 0:
            print(f"FAIL: --records exit code {rc}", file=sys.stderr)
            print(err, file=sys.stderr)
            sys.exit(1)
        assert_in("FRAME", out, "--records")
        assert_in("num=10", out, "--records")
        assert_in("num=11", out, "--records")
        assert_in("UDP_RECV", out, "--records")
        assert_in("payload=    9B", out, "--records")
        assert_in("HTTP_REQ", out, "--records")
        assert_in("GET", out, "--records")
        assert_in("http://example.com/mesh?id=abc", out, "--records")
        assert_in("HTTP_RESP", out, "--records")
        assert_in("status=200", out, "--records")
        assert_in("EQG_EVENT", out, "--records")
        assert_in("'TeleportFinish'", out, "--records")

        # Idx mode
        rc, out, err = run_list(path, "--idx")
        if rc != 0:
            print(f"FAIL: --idx exit code {rc}", file=sys.stderr)
            print(err, file=sys.stderr)
            sys.exit(1)
        assert_in("frame=      10", out, "--idx")
        assert_in("frame=      11", out, "--idx")

    print("PASS: nrpcap_synth_test format round-trip + inspector contract")


if __name__ == "__main__":
    main()
