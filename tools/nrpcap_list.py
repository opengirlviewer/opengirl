#!/usr/bin/env python3
"""
nrpcap_list.py — Network-replay capture file inspector (Phase 1).

Reads a .nrpcap file produced by Viewer.NetworkCapture and prints a
per-record summary. Validates the format spec at
memory/project_network_replay_capture_format_spec_v1.md.

Usage:
    python tools/nrpcap_list.py <capture.nrpcap> [--summary | --records | --idx]

Modes:
    --summary   counts per stream + total bytes (default)
    --records   one line per record
    --idx       print sidecar .idx contents

Sealed captures (header byte 25 bit0, and "; x-bg-sealed=1" on a response's
content type): asset bodies are encrypted to the recording PC. No key is
needed or used here: body sizes are shown as their plaintext length (the
stored body minus its 28-byte seal, 44 with header byte 25 bit2).

Exit codes:
    0 = clean parse
    1 = parse error (malformed file)
    2 = file missing / I/O error
"""

import argparse
import struct
import sys
from pathlib import Path

MAGIC = b"NRPCAP\x00\x00"
IDX_MAGIC = b"NRPIDX\x00\x00"
FORMAT_VERSION = 1

TAG_FRAME_MARKER = 0xFF
TAG_NAMES = {
    0x00: "UDP_RECV",
    0x01: "UDP_SEND",
    0x02: "HTTP_REQ",
    0x03: "HTTP_RESP",
    0x04: "EQG_EVENT",
}

HTTP_METHOD_NAMES = {0: "GET", 1: "POST", 2: "PUT", 3: "DELETE", 4: "PATCH", 255: "?"}

SEAL_FLAGS_OFFSET = 25          # header byte: bit0 asset bodies sealed, bit2 salted body layout
SEAL_BODIES = 0x01
SEAL_SALTED_LAYOUT = 0x04
SEALED_CTYPE_PARAM = "; x-bg-sealed=1"


_CAPTURE = None   # the file being read, named in every error line


def fail(msg, code=1):
    where = f"{_CAPTURE}: " if _CAPTURE else ""
    print(f"nrpcap_list: {where}{msg}", file=sys.stderr)
    sys.exit(code)


def read_exact(f, n, what):
    bs = f.read(n)
    if len(bs) != n:
        fail(f"unexpected EOF reading {what} (got {len(bs)} of {n} bytes)")
    return bs


def parse_header(f):
    hdr = read_exact(f, 32, "file header")
    magic = hdr[:8]
    if magic != MAGIC:
        fail(f"bad magic: expected {MAGIC!r}, got {magic!r}")
    (version,) = struct.unpack_from("<I", hdr, 8)
    if version != FORMAT_VERSION:
        fail(f"unsupported format version {version} (expected {FORMAT_VERSION})")
    (start_ns,) = struct.unpack_from("<Q", hdr, 12)
    (circuit_flags,) = struct.unpack_from("<I", hdr, 20)
    return {
        "version": version,
        "start_ns": start_ns,
        "circuit_flags": circuit_flags,
        "seal_flags": hdr[SEAL_FLAGS_OFFSET],
        "seal_fp": hdr[26:30].hex(),
    }


def iter_records(f, seal_flags=0):
    """Yield (offset, kind, fields_dict) for each record. EOF terminates."""
    seal_overhead = 44 if seal_flags & SEAL_SALTED_LAYOUT else 28
    while True:
        off = f.tell()
        tag_byte = f.read(1)
        if not tag_byte:
            return  # clean EOF
        tag = tag_byte[0]
        if tag == TAG_FRAME_MARKER:
            rest = read_exact(f, 13, "frame marker body")
            (_reserved, frame_num, wall_ns) = struct.unpack("<BIQ", rest)
            yield (off, "FRAME", {"frame_num": frame_num, "wall_ns": wall_ns})
            continue
        if tag not in TAG_NAMES:
            fail(f"unknown tag 0x{tag:02x} at offset {off}")
        env = read_exact(f, 14, "envelope header")
        (stream_seq, wall_ns, header_len) = struct.unpack("<IQH", env)
        sub_hdr = read_exact(f, header_len, "subprotocol header")
        payload_len_bs = read_exact(f, 4, "payload length")
        (payload_len,) = struct.unpack("<I", payload_len_bs)
        payload = read_exact(f, payload_len, "payload")
        fields = {
            "tag": TAG_NAMES[tag],
            "stream_seq": stream_seq,
            "wall_ns": wall_ns,
            "header_len": header_len,
            "payload_len": payload_len,
        }
        if tag == 0x02:  # HTTP_REQ
            method = sub_hdr[0]
            (req_id,) = struct.unpack_from("<I", sub_hdr, 1)
            (url_len,) = struct.unpack_from("<H", sub_hdr, 5)
            url = sub_hdr[7 : 7 + url_len].decode("utf-8", errors="replace")
            fields.update({
                "method": HTTP_METHOD_NAMES.get(method, f"?{method}"),
                "req_id": req_id,
                "url": url,
            })
        elif tag == 0x03:  # HTTP_RESP
            (status,) = struct.unpack_from("<H", sub_hdr, 0)
            (req_id,) = struct.unpack_from("<I", sub_hdr, 2)
            (ctype_len,) = struct.unpack_from("<H", sub_hdr, 6)
            ctype = sub_hdr[8 : 8 + ctype_len].decode("utf-8", errors="replace")
            sealed = bool(seal_flags & SEAL_BODIES) and ctype.endswith(SEALED_CTYPE_PARAM)
            if sealed:
                if payload_len < seal_overhead:
                    fail(f"sealed body at offset {off} is {payload_len} bytes, shorter than its {seal_overhead}-byte seal")
                ctype = ctype[: -len(SEALED_CTYPE_PARAM)]
            fields.update({
                "status": status,
                "req_id": req_id,
                "ctype": ctype,
                "sealed": sealed,
                "body_len": payload_len - seal_overhead if sealed else payload_len,
            })
        elif tag == 0x04:  # EQG_EVENT
            (msg_name_len,) = struct.unpack_from("<H", sub_hdr, 0)
            msg_name = sub_hdr[2 : 2 + msg_name_len].decode("utf-8", errors="replace")
            fields["msg_name"] = msg_name
        yield (off, fields["tag"], fields)


def parse_idx(idx_path):
    with open(idx_path, "rb") as f:
        hdr = read_exact(f, 16, "idx header")
        if hdr[:8] != IDX_MAGIC:
            fail(f"bad idx magic: {hdr[:8]!r}")
        (version,) = struct.unpack_from("<I", hdr, 8)
        if version != FORMAT_VERSION:
            fail(f"unsupported idx version {version}")
        entries = []
        while True:
            entry = f.read(16)
            if not entry:
                break
            if len(entry) != 16:
                fail(f"truncated idx entry ({len(entry)} of 16)")
            frame_num, _reserved, byte_offset = struct.unpack("<IIQ", entry)
            entries.append((frame_num, byte_offset))
        return entries


def cmd_summary(args):
    with open(args.path, "rb") as f:
        hdr = parse_header(f)
        counts = {"FRAME": 0}
        for k in TAG_NAMES.values():
            counts[k] = 0
        bytes_total = {k: 0 for k in counts}
        first_wall = None
        last_wall = 0
        sealed_count = 0
        sealed_plain = 0
        for off, kind, fields in iter_records(f, hdr["seal_flags"]):
            if fields.get("sealed"):
                sealed_count += 1
                sealed_plain += fields["body_len"]
            counts[kind] = counts.get(kind, 0) + 1
            wall = fields.get("wall_ns", 0)
            if first_wall is None:
                first_wall = wall
            last_wall = max(last_wall, wall)
            if kind != "FRAME":
                bytes_total[kind] += fields.get("payload_len", 0)
    print(f"== {args.path} ==")
    print(f"format version : {hdr['version']}")
    print(f"start time (ns): {hdr['start_ns']}")
    print(f"capture span   : {(last_wall - (first_wall or 0)) / 1e9:.3f} s")
    if hdr["seal_flags"] & SEAL_BODIES:
        print(f"asset bodies   : sealed to the recording PC (key fp {hdr['seal_fp']}); "
              f"{sealed_count} sealed responses, {sealed_plain:,} B before sealing")
    print()
    print(f"{'kind':<12} {'count':>10} {'bytes (payload)':>18}")
    print(f"{'-' * 12} {'-' * 10} {'-' * 18}")
    for k in ["FRAME", "UDP_RECV", "UDP_SEND", "HTTP_REQ", "HTTP_RESP", "EQG_EVENT"]:
        c = counts.get(k, 0)
        b = bytes_total.get(k, 0) if k != "FRAME" else 0
        print(f"{k:<12} {c:>10} {b:>18,}")
    print()
    idx_path = Path(args.path + ".idx")
    if idx_path.exists():
        entries = parse_idx(idx_path)
        print(f"sidecar idx : {idx_path.name} ({len(entries)} frame entries)")
    else:
        print(f"sidecar idx : (none)")


def cmd_records(args):
    with open(args.path, "rb") as f:
        hdr = parse_header(f)
        for off, kind, fields in iter_records(f, hdr["seal_flags"]):
            t_ms = fields.get("wall_ns", 0) / 1e6
            if kind == "FRAME":
                print(f"  off={off:>10} t={t_ms:>10.3f}ms FRAME       num={fields['frame_num']}")
            elif kind == "UDP_RECV" or kind == "UDP_SEND":
                print(
                    f"  off={off:>10} t={t_ms:>10.3f}ms {kind:<11} "
                    f"seq={fields['stream_seq']:<6} payload={fields['payload_len']:>5}B"
                )
            elif kind == "HTTP_REQ":
                url_short = fields["url"]
                if len(url_short) > 80:
                    url_short = url_short[:77] + "..."
                print(
                    f"  off={off:>10} t={t_ms:>10.3f}ms HTTP_REQ    "
                    f"reqId={fields['req_id']:<5} {fields['method']:<6} {url_short}"
                )
            elif kind == "HTTP_RESP":
                print(
                    f"  off={off:>10} t={t_ms:>10.3f}ms HTTP_RESP   "
                    f"reqId={fields['req_id']:<5} status={fields['status']} "
                    f"ctype={fields['ctype']!r} body={fields['body_len']:>7}B"
                    + (" sealed" if fields["sealed"] else "")
                )
            elif kind == "EQG_EVENT":
                print(
                    f"  off={off:>10} t={t_ms:>10.3f}ms EQG_EVENT   "
                    f"seq={fields['stream_seq']:<5} msg={fields['msg_name']!r} "
                    f"body={fields['payload_len']:>5}B"
                )


def cmd_idx(args):
    idx_path = args.path + ".idx"
    if not Path(idx_path).exists():
        fail(f"no sidecar {idx_path}", code=2)
    entries = parse_idx(idx_path)
    print(f"== {idx_path} ({len(entries)} entries) ==")
    for frame_num, byte_offset in entries:
        print(f"  frame={frame_num:>8} byte_offset={byte_offset:>12}")


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("path", help="capture .nrpcap file")
    mode = p.add_mutually_exclusive_group()
    mode.add_argument("--summary", action="store_true", help="counts per stream (default)")
    mode.add_argument("--records", action="store_true", help="one line per record")
    mode.add_argument("--idx", action="store_true", help="print sidecar .idx contents")
    args = p.parse_args()
    global _CAPTURE
    _CAPTURE = args.path
    if not Path(args.path).exists():
        fail("file not found", code=2)
    try:
        if args.records:
            cmd_records(args)
        elif args.idx:
            cmd_idx(args)
        else:
            cmd_summary(args)
    except SystemExit:
        raise
    except Exception as e:
        fail(f"parse error: {e}")


if __name__ == "__main__":
    main()
