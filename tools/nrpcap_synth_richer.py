#!/usr/bin/env python3
"""
nrpcap_synth_richer.py — Generate a richer synthetic .nrpcap for HC#2.

The HC#1 smoke capture (smoke.nrpcap, 6 records / 2 frames) was sufficient
to prove the deserializer + arg-parse paths. HC#2 wants richer content to
exercise the per-frame advancement logic and detect any non-deterministic
ordering inside the engine.

This generator writes a 5-frame capture with:
  - 5 frame markers (frames 100..104)
  - 7 UDP_RECV records spread across the 5 frames (varied payload sizes)
  - 3 HTTP_REQ + 3 HTTP_RESP pairs (2 distinct URLs; one URL hit twice)
  - with --with-eqg only: 3 EQG_EVENT records (varied msgNames + body sizes)

18 records by default, 21 with --with-eqg. Sufficient to exercise:
  - Multi-record per-frame drainage (some frames have 2-3 records)
  - URL-FIFO consumption (URL "http://example.com/mesh?id=hot" appears
    in two HTTP_REQ records → cache holds 2 entries; FIFO order matters)
  - (--with-eqg) EQG body-size variance for trajectory hash sensitivity

DEFAULT = NO EQG_EVENT records (2026-12-14): a synthetic capture carries no
EventQueueGet grant, and the viewer's replay only ends once its event-queue
messages are drained, which needs that grant; with EQG records the replay can
never finish (tools/replay.ps1 stops it, rule B). Without them it replays to
the end. --with-eqg writes the original HC#2 shape (byte-identical to before).
It also creates an EMPTY asset bundle <output>.assets/ beside the capture: a
synthetic capture fetches nothing from a disk cache, so the empty bundle is
its true bundle, and tools/replay.ps1 refuses a capture without one.

Usage:  python tools/nrpcap_synth_richer.py [<output_path>] [--with-eqg]
        (no path → writes to ./captures/synth_hc2.nrpcap)

Validates by listing the produced file via tools/nrpcap_list.py if present.
"""

import argparse
import os
import struct
import sys
import subprocess

MAGIC = b"NRPCAP\x00\x00"

THIS_DIR = os.path.dirname(os.path.abspath(__file__))
LIST_TOOL = os.path.join(THIS_DIR, "nrpcap_list.py")


def frame_marker(frame_num: int, wall_ns: int) -> bytes:
    return struct.pack("<BBIQ", 0xFF, 0, frame_num, wall_ns)


def udp_recv(seq: int, wall_ns: int, payload: bytes) -> bytes:
    return (
        struct.pack("<BIQH", 0x00, seq, wall_ns, 0)
        + struct.pack("<I", len(payload))
        + payload
    )


def http_req(seq: int, wall_ns: int, req_id: int, url: bytes, body: bytes = b"") -> bytes:
    sub = struct.pack("<BIH", 0, req_id, len(url)) + url
    return (
        struct.pack("<BIQH", 0x02, seq, wall_ns, len(sub))
        + sub
        + struct.pack("<I", len(body))
        + body
    )


def http_resp(seq: int, wall_ns: int, req_id: int, status: int, ctype: bytes, body: bytes) -> bytes:
    sub = struct.pack("<HIH", status, req_id, len(ctype)) + ctype
    return (
        struct.pack("<BIQH", 0x03, seq, wall_ns, len(sub))
        + sub
        + struct.pack("<I", len(body))
        + body
    )


def eqg_event(seq: int, wall_ns: int, msg_name: bytes, body: bytes) -> bytes:
    sub = struct.pack("<H", len(msg_name)) + msg_name
    return (
        struct.pack("<BIQH", 0x04, seq, wall_ns, len(sub))
        + sub
        + struct.pack("<I", len(body))
        + body
    )


def write_capture(path: str, with_eqg: bool = False) -> None:
    parts = []

    def eqg(seq: int, wall_ns: int, msg_name: bytes, body: bytes) -> None:
        if with_eqg:
            parts.append(eqg_event(seq, wall_ns, msg_name, body))

    # Valid LLSD-binary tag bytes (LLCommon/LLSDSerialize.hs):
    #   0x21 = LLSDUndefined  (1 byte total — simplest valid body)
    #   0x73 = LLSDString     (1 byte tag + 4 bytes BE length + bytes)
    #   0x69 = LLSDInteger    (1 byte tag + 4 bytes BE int32)
    llsd_undefined = b"\x21"
    llsd_string_hi = b"\x73" + struct.pack(">I", 2) + b"hi"
    llsd_int_42    = b"\x69" + struct.pack(">i", 42)

    # Frame 100 (capture-start; 1 UDP, 1 EQG, 1 HTTP req+resp)
    parts.append(frame_marker(100, 1_000_000))
    parts.append(udp_recv(1, 1_100_000, b"udp-frame100-pkt-A"))
    parts.append(http_req(1, 1_200_000, 1, b"http://example.com/mesh?id=hot", b""))
    eqg(1, 1_300_000, b"ParcelProperties", llsd_undefined)
    parts.append(http_resp(1, 1_400_000, 1, 200, b"application/octet-stream",
                            b"meshbody-instance-1"))

    # Frame 101 (2 UDP records, no other traffic)
    parts.append(frame_marker(101, 2_000_000))
    parts.append(udp_recv(2, 2_100_000, b"udp-frame101-pkt-B-larger-payload"))
    parts.append(udp_recv(3, 2_200_000, b"u3"))

    # Frame 102 (3 records: 1 UDP, 1 EQG, 1 HTTP pair)
    parts.append(frame_marker(102, 3_000_000))
    parts.append(udp_recv(4, 3_100_000, b"udp-frame102-D"))
    parts.append(http_req(2, 3_200_000, 2, b"http://example.com/texture?uuid=abc", b""))
    eqg(2, 3_300_000, b"TeleportFinish", llsd_string_hi)
    parts.append(http_resp(2, 3_400_000, 2, 200, b"image/jp2",
                            b"texture-bytes-2x"))

    # Frame 103 (2nd hit on the "hot" mesh URL — exercises URL-FIFO consumption)
    parts.append(frame_marker(103, 4_000_000))
    parts.append(http_req(3, 4_100_000, 3, b"http://example.com/mesh?id=hot", b""))
    parts.append(http_resp(3, 4_200_000, 3, 200, b"application/octet-stream",
                            b"meshbody-instance-2-different-bytes"))
    parts.append(udp_recv(5, 4_300_000, b"udp-frame103-E"))

    # Frame 104 (final frame: 2 UDP, 1 EQG)
    parts.append(frame_marker(104, 5_000_000))
    parts.append(udp_recv(6, 5_100_000, b"udp-frame104-F"))
    parts.append(udp_recv(7, 5_200_000, b"udp-frame104-G-final"))
    eqg(3, 5_300_000, b"GenericMessage", llsd_int_42)

    # File header (32 bytes)
    file_header = (
        MAGIC
        + struct.pack("<I", 1)                                 # version
        + struct.pack("<Q", 1_700_000_000_000_000_000)         # start_ns
        + struct.pack("<I", 0)                                 # circuit_flags
        + b"\x00" * 8                                          # reserved
    )
    assert len(file_header) == 32

    body = b"".join(parts)
    with open(path, "wb") as f:
        f.write(file_header)
        f.write(body)

    # The empty asset bundle (see the module docstring); an existing one is left as it is.
    os.makedirs(path + ".assets", exist_ok=True)

    print(f"wrote {path}: {len(file_header) + len(body)} bytes "
          f"({len(parts)} records, 5 frames, 2 unique URLs, "
          f"{'3 EQG_EVENT records' if with_eqg else 'no EQG_EVENT records'}) + empty {path}.assets")


def main() -> None:
    ap = argparse.ArgumentParser(
        description="Write a small synthetic .nrpcap (5 frames, no real person in it) plus an empty asset bundle.")
    ap.add_argument("out", nargs="?", default=os.path.join(
        os.path.dirname(THIS_DIR), "captures", "synth_hc2.nrpcap"),
        help="output .nrpcap path (default: <repo>/captures/synth_hc2.nrpcap)")
    ap.add_argument("--with-eqg", action="store_true",
                    help="add the 3 EQG_EVENT records of the original HC#2 shape (such a capture cannot replay to its end)")
    args = ap.parse_args()
    out = args.out
    if os.path.dirname(out):
        os.makedirs(os.path.dirname(out), exist_ok=True)
    write_capture(out, with_eqg=args.with_eqg)

    # Optional: validate by running nrpcap_list.py --summary if present
    if os.path.exists(LIST_TOOL):
        proc = subprocess.run(
            [sys.executable, LIST_TOOL, out, "--summary"],
            capture_output=True, text=True,
        )
        if proc.returncode == 0:
            print("--- nrpcap_list.py --summary ---")
            print(proc.stdout)
        else:
            print(f"WARN: nrpcap_list.py exited {proc.returncode}: {proc.stderr}",
                  file=sys.stderr)


if __name__ == "__main__":
    main()
