#!/usr/bin/env python3
"""Audit avatar object-delivery and mesh-fetch intent in an .nrpcap.

This deliberately reads raw capture records rather than a cloud-retirement or
draw event stream: a failure before either trigger must remain observable.
Mesh-child presence is not called renderable body input: rigging/skin metadata
must be inspected separately before renderer attribution.

Examples:
  python tools/nrpcap_avatar_audit.py CAPTURE \
      --census-jsonl launch_census.jsonl --checkpoint 600 \
      --target-class no-rigged-body \
      --mesh-fetch-ledger CAPTURE.meshfetch.jsonl --json out.json
  python tools/nrpcap_avatar_audit.py CAPTURE \
      --target UUID:LID --checkpoint 600

Exit 0 means a clean parse.  Exit 1 means the capture was malformed or no
targets were selected; target classifications are data, not process failures.
"""

from __future__ import annotations

import argparse
import json
import re
import struct
import sys
import uuid
from collections import Counter
from dataclasses import dataclass
from pathlib import Path
from typing import Iterator, Optional


MAGIC = b"NRPCAP\x00\x00"
FORMAT_VERSION = 1
# Sealed captures: header byte 25 holds the seal flags (bit0 = asset bodies sealed, bit2 = the salted body layout).
# A sealed HTTP body is [salt(16)] || nonce(12) || ciphertext || tag(16), and its content type ends with
# SEALED_CTYPE_PARAM, so the plaintext length needs no key. A sealed capture's bundle entries are <uuid>.<ext>.bgs.
SEAL_FLAGS_OFFSET = 25
SEAL_BODIES = 0x01
SEAL_SALTED_LAYOUT = 0x04
SEALED_CTYPE_PARAM = "; x-bg-sealed=1"
SEALED_BUNDLE_SUFFIX = ".bgs"
PACKET_HEADER_SIZE = 6
ZERO_CODE_FLAG = 0x80
ACK_FLAG = 0x10
UUID_RE = re.compile(
    r"[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-"
    r"[0-9a-fA-F]{4}-[0-9a-fA-F]{12}"
)


class AuditError(Exception):
    pass


@dataclass(frozen=True)
class Target:
    avatar_uuid: str
    avatar_lid: int


@dataclass(frozen=True)
class ObjectRecord:
    object_uuid: str
    local_id: int
    pcode: int
    parent_id: int
    mesh_uuid: Optional[str]
    frame: int
    wall_ns: int
    opcode: str
    texture_entry: bytes


@dataclass(frozen=True)
class CensusSelection:
    targets: list[Target]
    population_total: Optional[int]
    checkpoint_record: Optional[dict]


@dataclass(frozen=True)
class HttpRequest:
    request_id: int
    url: str
    mesh_uuid: Optional[str]
    frame: int
    wall_ns: int


@dataclass(frozen=True)
class HttpResponse:
    request_id: int
    status: int
    body_bytes: int
    frame: int
    wall_ns: int


def need(data: bytes, off: int, size: int, what: str) -> None:
    if off < 0 or size < 0 or off + size > len(data):
        raise AuditError(
            f"truncated {what}: need [{off},{off + size}), have {len(data)} bytes"
        )


def u16(data: bytes, off: int) -> int:
    need(data, off, 2, "u16")
    return struct.unpack_from("<H", data, off)[0]


def u32(data: bytes, off: int) -> int:
    need(data, off, 4, "u32")
    return struct.unpack_from("<I", data, off)[0]


def uuid_text(data: bytes, off: int = 0) -> str:
    need(data, off, 16, "uuid")
    return str(uuid.UUID(bytes=data[off : off + 16]))


def skip_var1(data: bytes, off: int, what: str) -> int:
    need(data, off, 1, what + " length")
    end = off + 1 + data[off]
    need(data, off, end - off, what)
    return end


def skip_var2(data: bytes, off: int, what: str) -> int:
    length = u16(data, off)
    end = off + 2 + length
    need(data, off, end - off, what)
    return end


def skip_c_string(data: bytes, off: int, what: str) -> int:
    end = data.find(b"\x00", off)
    if end < 0:
        raise AuditError(f"unterminated {what}")
    return end + 1


def parse_mesh_extra(count: int, data: bytes) -> Optional[str]:
    off = 0
    mesh = None
    for index in range(count):
        need(data, off, 6, f"extra-param[{index}] header")
        kind = u16(data, off)
        size = u32(data, off + 2)
        start = off + 6
        need(data, start, size, f"extra-param[{index}] body")
        if kind in (0x30, 0x60) and size >= 17 and data[start + 16] & 0x07 == 5:
            mesh = uuid_text(data, start)
        off = start + size
    if off != len(data):
        raise AuditError(
            f"extra-param trailing bytes: parsed {off}, field contains {len(data)}"
        )
    return mesh


def parse_full_block(
    data: bytes, frame: int, wall_ns: int
) -> tuple[ObjectRecord, bytes]:
    need(data, 0, 40, "ObjectUpdate fixed fields")
    local_id = u32(data, 0)
    object_uuid = uuid_text(data, 5)
    pcode = data[25]
    off = skip_var1(data, 40, "ObjectData")
    need(data, off, 8, "ParentID/UpdateFlags")
    parent_id = u32(data, off)
    off += 8
    need(data, off, 23, "volume params")
    off += 23
    te_len = u16(data, off)
    te_start = off + 2
    need(data, te_start, te_len, "TextureEntry")
    texture_entry = data[te_start : te_start + te_len]
    off = te_start + te_len
    off = skip_var1(data, off, "TextureAnim")
    off = skip_var2(data, off, "NameValue")
    off = skip_var2(data, off, "Data")
    off = skip_var1(data, off, "Text")
    need(data, off, 4, "TextColor")
    off += 4
    off = skip_var1(data, off, "MediaURL")
    off = skip_var1(data, off, "PSBlock")
    need(data, off, 1, "ExtraParams length")
    ep_len = data[off]
    need(data, off + 1, ep_len, "ExtraParams")
    ep = data[off + 1 : off + 1 + ep_len]
    mesh = parse_mesh_extra(ep[0], ep[1:]) if ep else None
    off += 1 + ep_len
    need(data, off, 66, "ObjectUpdate fixed tail")
    off += 66
    return (
        ObjectRecord(
            object_uuid,
            local_id,
            pcode,
            parent_id,
            mesh,
            frame,
            wall_ns,
            "High12",
            texture_entry,
        ),
        data[off:],
    )


def parse_full_objects(payload: bytes, frame: int, wall_ns: int) -> list[ObjectRecord]:
    need(payload, 0, 11, "ObjectUpdate header")
    count = payload[10]
    rest = payload[11:]
    result = []
    for index in range(count):
        try:
            obj, rest = parse_full_block(rest, frame, wall_ns)
        except AuditError as exc:
            raise AuditError(f"ObjectUpdate block {index + 1}/{count}: {exc}") from exc
        result.append(obj)
    if rest:
        raise AuditError(f"ObjectUpdate has {len(rest)} trailing bytes")
    return result


def parse_compressed_blob(data: bytes, frame: int, wall_ns: int) -> ObjectRecord:
    need(data, 0, 84, "ObjectUpdateCompressed fixed fields")
    object_uuid = uuid_text(data)
    local_id = u32(data, 16)
    pcode = data[20]
    special = u32(data, 64)
    off = 84
    if special & 0x80:
        need(data, off, 12, "compressed angular velocity")
        off += 12
    parent_id = 0
    if special & 0x20:
        parent_id = u32(data, off)
        off += 4
    if special & 0x02:
        need(data, off, 1, "compressed tree data")
        off += 1
    elif special & 0x01:
        off = skip_var1(data, off, "compressed scratchpad")
    if special & 0x04:
        off = skip_c_string(data, off, "compressed text")
        need(data, off, 4, "compressed text color")
        off += 4
    if special & 0x200:
        off = skip_c_string(data, off, "compressed media URL")
    if special & 0x08:
        need(data, off, 86, "compressed particle block")
        off += 86
    need(data, off, 1, "compressed ExtraParams count")
    ep_count = data[off]
    ep_start = off + 1
    ep_end = ep_start
    for index in range(ep_count):
        need(data, ep_end, 6, f"compressed extra-param[{index}] header")
        size = u32(data, ep_end + 2)
        need(data, ep_end + 6, size, f"compressed extra-param[{index}] body")
        ep_end += 6 + size
    mesh = parse_mesh_extra(ep_count, data[ep_start:ep_end])
    off = ep_end
    if special & 0x10:
        need(data, off, 25, "compressed sound")
        off += 25
    if special & 0x100:
        off = skip_c_string(data, off, "compressed NameValue")
    need(data, off, 23, "compressed path/profile params")
    off += 23
    te_len = u32(data, off)
    off += 4
    need(data, off, te_len, "compressed TextureEntry")
    texture_entry = data[off : off + te_len]
    off += te_len
    # Production's compressed decoder deliberately stops after TextureEntry.
    # Some simulator variants append fields OpenGirl does not consume (20-byte
    # tails occur in the locked capture). They are inside the outer length, so
    # they cannot desynchronise the next block and are not truncation.
    return ObjectRecord(
        object_uuid,
        local_id,
        pcode,
        parent_id,
        mesh,
        frame,
        wall_ns,
        "High13",
        texture_entry,
    )


def parse_compressed_objects(
    payload: bytes, frame: int, wall_ns: int
) -> list[ObjectRecord]:
    need(payload, 0, 11, "ObjectUpdateCompressed header")
    count = payload[10]
    off = 11
    result = []
    for index in range(count):
        need(payload, off, 6, f"ObjectUpdateCompressed block {index + 1} header")
        length = u16(payload, off + 4)
        need(payload, off + 6, length, f"ObjectUpdateCompressed block {index + 1}")
        try:
            result.append(
                parse_compressed_blob(
                    payload[off + 6 : off + 6 + length], frame, wall_ns
                )
            )
        except AuditError as exc:
            raise AuditError(
                f"ObjectUpdateCompressed block {index + 1}/{count}: {exc}"
            ) from exc
        off += 6 + length
    if off != len(payload):
        raise AuditError(
            f"ObjectUpdateCompressed has {len(payload) - off} trailing bytes"
        )
    return result


def zero_decode(packet: bytes) -> bytes:
    if len(packet) <= PACKET_HEADER_SIZE:
        return packet
    out = bytearray(packet[:PACKET_HEADER_SIZE])
    pos = PACKET_HEADER_SIZE
    while pos < len(packet):
        byte = packet[pos]
        pos += 1
        if byte != 0:
            out.append(byte)
        elif pos >= len(packet):
            out.append(0)
        else:
            count = packet[pos]
            pos += 1
            out.extend(b"\x00" * count)
        if len(out) - PACKET_HEADER_SIZE > 65536:
            raise AuditError("zero-coded packet expands beyond 65536-byte body")
    return bytes(out)


def decode_packet(packet: bytes) -> tuple[str, bytes]:
    need(packet, 0, PACKET_HEADER_SIZE, "LLUDP packet header")
    flags = packet[0]
    if flags & ACK_FLAG:
        need(packet, len(packet) - 1, 1, "appended ACK count")
        ack_count = packet[-1]
        ack_start = len(packet) - 1 - 4 * ack_count
        if ack_start < PACKET_HEADER_SIZE:
            raise AuditError("appended ACK list overlaps packet header")
        packet = packet[:ack_start]
    if flags & ZERO_CODE_FLAG:
        packet = zero_decode(packet)
    body = packet[PACKET_HEADER_SIZE:]
    # Byte 5 (plain) counts extra-header bytes AFTER the message number, inside the
    # zero-coded part: skipped after the number, before the payload.
    extra = packet[5]
    need(body, 0, 1, "message id")
    if body[0] != 0xFF:
        need(body, 1, extra, "extra header")
        return f"High{body[0]}", body[1 + extra:]
    need(body, 0, 2, "medium/low message id")
    if body[1] != 0xFF:
        need(body, 2, extra, "extra header")
        return f"Medium{body[1]}", body[2 + extra:]
    need(body, 0, 4, "low message id")
    need(body, 4, extra, "extra header")
    return f"Low{(body[2] << 8) | body[3]}", body[4 + extra:]


def iter_capture(path: Path) -> Iterator[tuple[str, dict, bytes]]:
    with path.open("rb") as handle:
        header = handle.read(32)
        if len(header) != 32 or header[:8] != MAGIC:
            raise AuditError("bad or truncated nrpcap header")
        if u32(header, 8) != FORMAT_VERSION:
            raise AuditError(f"unsupported nrpcap version {u32(header, 8)}")
        seal_flags = header[SEAL_FLAGS_OFFSET]
        while True:
            offset = handle.tell()
            raw_tag = handle.read(1)
            if not raw_tag:
                return
            tag = raw_tag[0]
            if tag == 0xFF:
                body = handle.read(13)
                if len(body) != 13:
                    raise AuditError(f"truncated frame marker at offset {offset}")
                _reserved, frame, wall_ns = struct.unpack("<BIQ", body)
                yield "FRAME", {"frame": frame, "wall_ns": wall_ns}, b""
                continue
            names = {
                0x00: "UDP_RECV",
                0x01: "UDP_SEND",
                0x02: "HTTP_REQ",
                0x03: "HTTP_RESP",
                0x04: "EQG_EVENT",
            }
            if tag not in names:
                raise AuditError(f"unknown record tag 0x{tag:02x} at offset {offset}")
            envelope = handle.read(14)
            if len(envelope) != 14:
                raise AuditError(f"truncated envelope at offset {offset}")
            stream_seq, wall_ns, header_len = struct.unpack("<IQH", envelope)
            subheader = handle.read(header_len)
            if len(subheader) != header_len:
                raise AuditError(f"truncated subheader at offset {offset}")
            raw_length = handle.read(4)
            if len(raw_length) != 4:
                raise AuditError(f"truncated payload length at offset {offset}")
            length = struct.unpack("<I", raw_length)[0]
            payload = handle.read(length)
            if len(payload) != length:
                raise AuditError(f"truncated payload at offset {offset}")
            yield names[tag], {
                "offset": offset,
                "stream_seq": stream_seq,
                "wall_ns": wall_ns,
                "subheader": subheader,
                "seal_flags": seal_flags,
            }, payload


def target_from_text(value: str) -> Target:
    try:
        raw_uuid, raw_lid = value.rsplit(":", 1)
        return Target(str(uuid.UUID(raw_uuid)), int(raw_lid, 10))
    except (ValueError, AttributeError) as exc:
        raise argparse.ArgumentTypeError("target must be UUID:LID") from exc


def load_census_targets(
    path: Path, checkpoint: int, target_class: str
) -> CensusSelection:
    eligible_by_frame: list[set[Target]] = []
    selected_record = None
    for raw in path.read_text(encoding="utf-8").splitlines():
        if not raw.strip():
            continue
        record = json.loads(raw)
        frame = record.get("pcap_frame_num")
        if record.get("record_type") != "launch_population_checkpoint":
            continue
        if not isinstance(frame, int) or frame > checkpoint:
            continue
        if selected_record is None or frame > selected_record["pcap_frame_num"]:
            selected_record = record
        draw_distance = float(record["draw_distance"])
        if target_class == "legacy-blank-unobserved":
            rows = record.get("blank_avatars", [])
            eligible = lambda row: row.get("ready_map_state") == "UNOBSERVED"
        else:
            rows = record.get("avatars", [])
            eligible = lambda row: (
                row.get("body_input_state") != "CONFIRMED_RIGGED_BODY"
            )
        eligible_by_frame.append({
            Target(str(uuid.UUID(row["avatar_uuid"])), int(row["avatar_lid"]))
            for row in rows
            if eligible(row)
            and row.get("post_cull_root_visible") is True
            and float(row.get("distance_m", float("inf"))) <= draw_distance + 1.0e-4
        })
    if not eligible_by_frame:
        raise AuditError("census contains no eligible checkpoints")
    assert selected_record is not None
    return CensusSelection(
        sorted(set.intersection(*eligible_by_frame), key=lambda target: target.avatar_lid),
        int(selected_record["population_total"]),
        selected_record,
    )


def parse_http_req(subheader: bytes, frame: int, wall_ns: int) -> HttpRequest:
    need(subheader, 0, 7, "HTTP request subheader")
    request_id = u32(subheader, 1)
    length = u16(subheader, 5)
    need(subheader, 7, length, "HTTP request URL")
    if 7 + length != len(subheader):
        raise AuditError(
            f"HTTP request subheader has {len(subheader) - 7 - length} trailing bytes"
        )
    url = subheader[7 : 7 + length].decode("utf-8", errors="replace")
    matches = UUID_RE.findall(url)
    mesh_uuid = str(uuid.UUID(matches[-1])) if "mesh" in url.lower() and matches else None
    return HttpRequest(request_id, url, mesh_uuid, frame, wall_ns)


def sealed_body_overhead(seal_flags: int, content_type: str) -> int:
    """Bytes a sealed body adds to its plaintext, or 0 when this record is not sealed."""
    if not (seal_flags & SEAL_BODIES) or not content_type.endswith(SEALED_CTYPE_PARAM):
        return 0
    return 44 if seal_flags & SEAL_SALTED_LAYOUT else 28


def parse_http_resp(
    subheader: bytes, payload: bytes, frame: int, wall_ns: int, seal_flags: int = 0
) -> HttpResponse:
    need(subheader, 0, 8, "HTTP response subheader")
    status = u16(subheader, 0)
    request_id = u32(subheader, 2)
    length = u16(subheader, 6)
    need(subheader, 8, length, "HTTP response content type")
    if 8 + length != len(subheader):
        raise AuditError(
            f"HTTP response subheader has {len(subheader) - 8 - length} trailing bytes"
        )
    content_type = subheader[8 : 8 + length].decode("utf-8", errors="replace")
    overhead = sealed_body_overhead(seal_flags, content_type)
    if len(payload) < overhead:
        raise AuditError(
            f"sealed HTTP response body is {len(payload)} bytes, shorter than its {overhead}-byte seal"
        )
    return HttpResponse(request_id, status, len(payload) - overhead, frame, wall_ns)


def parse_cached_probes(payload: bytes) -> list[int]:
    need(payload, 0, 11, "ObjectUpdateCached header")
    count = payload[10]
    entries = payload[11:]
    need(entries, 0, count * 12, "ObjectUpdateCached entries")
    if len(entries) != count * 12:
        raise AuditError(
            f"ObjectUpdateCached has {len(entries) - count * 12} trailing bytes"
        )
    return [u32(entries, index * 12) for index in range(count)]


def parse_request_multiple_objects(payload: bytes) -> list[int]:
    need(payload, 0, 33, "RequestMultipleObjects AgentData/count")
    count = payload[32]
    entries = payload[33:]
    need(entries, 0, count * 5, "RequestMultipleObjects entries")
    if len(entries) != count * 5:
        raise AuditError(
            f"RequestMultipleObjects has {len(entries) - count * 5} trailing bytes"
        )
    return [u32(entries, index * 5 + 1) for index in range(count)]


def load_mesh_fetch_ledger(path: Path) -> list[dict]:
    events = []
    header_seen = False
    for line_number, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        if not raw.strip():
            continue
        try:
            row = json.loads(raw)
        except json.JSONDecodeError as exc:
            raise AuditError(f"mesh-fetch ledger line {line_number}: {exc}") from exc
        if row.get("record_type") == "mesh_fetch_ledger_header":
            if row.get("schema") not in ("opengirl-mesh-fetch-ledger-v1", "babygirl-mesh-fetch-ledger-v1"):  # [NAME-SCRUB] files made before the rename
                raise AuditError(
                    f"mesh-fetch ledger line {line_number}: unsupported schema"
                )
            header_seen = True
            continue
        required = {
            "record_type", "event", "mesh_uuid", "render_frame",
            "population_total", "attempt", "source", "byte_count",
        }
        if row.get("record_type") != "mesh_fetch_event" or not required <= row.keys():
            raise AuditError(
                f"mesh-fetch ledger line {line_number}: malformed event record"
            )
        try:
            row["mesh_uuid"] = str(uuid.UUID(row["mesh_uuid"]))
            for key in ("render_frame", "population_total", "attempt", "byte_count"):
                row[key] = int(row[key])
        except (ValueError, TypeError, AttributeError) as exc:
            raise AuditError(
                f"mesh-fetch ledger line {line_number}: invalid typed field"
            ) from exc
        if row["event"] not in {
            "issued", "reply_received", "timed_out", "failed", "decode_failed", "ready"
        } and not row["event"].startswith("decision_"):
            raise AuditError(
                f"mesh-fetch ledger line {line_number}: unknown event {row['event']!r}"
            )
        if row["source"] not in {"http", "disk", "unknown"}:
            raise AuditError(
                f"mesh-fetch ledger line {line_number}: unknown source {row['source']!r}"
            )
        events.append(row)
    if not header_seen:
        raise AuditError("mesh-fetch ledger has no v1 header")
    return events


def bundle_mesh_present(capture_path: Path, mesh_uuid: str) -> bool:
    assets = Path(str(capture_path) + ".assets")
    return any(
        (assets / name).is_file()
        for name in (mesh_uuid + ".mesh", mesh_uuid + ".mesh" + SEALED_BUNDLE_SUFFIX)
    )


def audit(
    path: Path,
    targets: list[Target],
    checkpoint: int,
    population_total: Optional[int] = None,
    checkpoint_rows: Optional[dict[str, dict]] = None,
    ledger_events: Optional[list[dict]] = None,
) -> dict:
    target_by_uuid = {target.avatar_uuid: target for target in targets}
    target_by_lid = {target.avatar_lid: target for target in targets}
    records = Counter()
    messages = Counter()
    current_frame = 0
    frame_markers: dict[int, int] = {}
    object_records: list[ObjectRecord] = []
    appearances: dict[str, list[dict]] = {target.avatar_uuid: [] for target in targets}
    animations: Counter[str] = Counter()
    cached_events: dict[int, list[dict]] = {}
    object_request_events: dict[int, list[dict]] = {}
    terse: Counter[int] = Counter()
    http_requests: list[HttpRequest] = []
    http_responses: list[HttpResponse] = []

    for kind, meta, payload in iter_capture(path):
        records[kind] += 1
        if kind == "FRAME":
            current_frame = int(meta["frame"])
            frame_markers[current_frame] = int(meta["wall_ns"])
            continue
        if kind == "HTTP_REQ":
            http_requests.append(
                parse_http_req(
                    meta["subheader"], current_frame, int(meta["wall_ns"])
                )
            )
            continue
        if kind == "HTTP_RESP":
            http_responses.append(
                parse_http_resp(
                    meta["subheader"], payload, current_frame, int(meta["wall_ns"]),
                    int(meta["seal_flags"]),
                )
            )
            continue
        if kind not in ("UDP_RECV", "UDP_SEND"):
            continue
        opcode, message_payload = decode_packet(payload)
        messages[f"{kind}:{opcode}"] += 1
        if kind == "UDP_SEND" and opcode == "Medium3":
            for lid in parse_request_multiple_objects(message_payload):
                object_request_events.setdefault(lid, []).append({
                    "frame": current_frame,
                    "wall_ns": int(meta["wall_ns"]),
                })
            continue
        if kind != "UDP_RECV":
            continue
        if opcode == "High12":
            object_records.extend(
                parse_full_objects(
                    message_payload, current_frame, int(meta["wall_ns"])
                )
            )
        elif opcode == "High13":
            object_records.extend(
                parse_compressed_objects(
                    message_payload, current_frame, int(meta["wall_ns"])
                )
            )
        elif opcode == "High14":
            for lid in parse_cached_probes(message_payload):
                cached_events.setdefault(lid, []).append({
                    "frame": current_frame,
                    "wall_ns": int(meta["wall_ns"]),
                })
        elif opcode == "High15":
            need(message_payload, 0, 11, "ImprovedTerseObjectUpdate header")
            count = message_payload[10]
            off = 11
            for index in range(count):
                need(message_payload, off, 1, f"terse block {index + 1} length")
                length = message_payload[off]
                need(message_payload, off + 1, length, f"terse block {index + 1}")
                blob = message_payload[off + 1 : off + 1 + length]
                if len(blob) >= 4:
                    lid = u32(blob, 0)
                    if lid in target_by_lid:
                        terse[lid] += 1
                off += 1 + length
                te_len = u16(message_payload, off)
                need(message_payload, off + 2, te_len, f"terse block {index + 1} TE")
                off += 2 + te_len
            if off != len(message_payload):
                raise AuditError(
                    f"ImprovedTerseObjectUpdate has {len(message_payload) - off} trailing bytes"
                )
        elif opcode == "High20":
            need(message_payload, 0, 16, "AvatarAnimation sender")
            sender = uuid_text(message_payload)
            if sender in target_by_uuid:
                animations[sender] += 1
        elif opcode == "Low158":
            need(message_payload, 0, 19, "AvatarAppearance sender/TE length")
            sender = uuid_text(message_payload)
            if sender in target_by_uuid:
                te_len = u16(message_payload, 17)
                need(message_payload, 19, te_len, "AvatarAppearance TextureEntry")
                vp_off = 19 + te_len
                need(message_payload, vp_off, 1, "AvatarAppearance visual-param count")
                vp_count = message_payload[vp_off]
                need(message_payload, vp_off + 1, vp_count, "AvatarAppearance visual params")
                appearances[sender].append({
                    "frame": current_frame,
                    "texture_entry_bytes": te_len,
                    "visual_param_bytes": vp_count,
                })

    root_records: dict[int, list[ObjectRecord]] = {
        target.avatar_lid: [] for target in targets
    }
    children: dict[int, list[ObjectRecord]] = {target.avatar_lid: [] for target in targets}
    for record in object_records:
        target = target_by_uuid.get(record.object_uuid) or target_by_lid.get(record.local_id)
        if target is not None and record.local_id == target.avatar_lid:
            root_records[target.avatar_lid].append(record)
        if record.parent_id in target_by_lid:
            children[record.parent_id].append(record)

    responses_by_id: dict[int, list[HttpResponse]] = {}
    for response in http_responses:
        responses_by_id.setdefault(response.request_id, []).append(response)
    mesh_requests = [request for request in http_requests if request.mesh_uuid]
    mesh_requests_by_uuid: dict[str, list[HttpRequest]] = {}
    for request in mesh_requests:
        assert request.mesh_uuid is not None
        mesh_requests_by_uuid.setdefault(request.mesh_uuid, []).append(request)
    ledger_by_uuid: dict[str, list[dict]] = {}
    for event in ledger_events or []:
        ledger_by_uuid.setdefault(event["mesh_uuid"], []).append(event)

    def request_has_success(request: HttpRequest, by_checkpoint: bool) -> bool:
        return any(
            200 <= response.status < 300
            and response.body_bytes >= 32
            and (not by_checkpoint or response.frame <= checkpoint)
            for response in responses_by_id.get(request.request_id, [])
        )

    def request_has_failure(request: HttpRequest, by_checkpoint: bool) -> bool:
        return any(
            (not (200 <= response.status < 300) or response.body_bytes < 32)
            and (not by_checkpoint or response.frame <= checkpoint)
            for response in responses_by_id.get(request.request_id, [])
        )

    def mesh_fetch_state(mesh_uuid: str, by_checkpoint: bool) -> str:
        requests = [
            request for request in mesh_requests_by_uuid.get(mesh_uuid, [])
            if not by_checkpoint or request.frame <= checkpoint
        ]
        events = [
            event for event in ledger_by_uuid.get(mesh_uuid, [])
            if not by_checkpoint or event["render_frame"] <= checkpoint
        ]
        http_reply = any(
            event["event"] in {"reply_received", "ready"}
            and event["source"] == "http"
            for event in events
        )
        disk_reply = any(
            event["event"] in {"reply_received", "ready"}
            and event["source"] == "disk"
            for event in events
        )
        captured_success = any(request_has_success(request, by_checkpoint) for request in requests)
        if http_reply and not captured_success:
            return "MESH_FETCH_REPLY_NOT_RECORDED"
        if captured_success:
            return "MESH_FETCH_REPLY_RECORDED"
        if disk_reply:
            return "MESH_AVAILABLE_LOCAL"
        if any(
            event["event"] in {"timed_out", "failed", "decode_failed"}
            for event in events
        ):
            return "MESH_FETCH_FAILED"
        if any(request_has_failure(request, by_checkpoint) for request in requests):
            return "MESH_FETCH_FAILED"
        if any(event["event"] == "issued" for event in events) or requests:
            return "MESH_FETCH_ISSUED_NO_REPLY"
        decisions = [
            event["event"][len("decision_"):]
            for event in events if event["event"].startswith("decision_")
        ]
        if decisions:
            return {
                "queued": "MESH_QUEUED_NOT_ISSUED",
                "resolved": "MESH_ALREADY_RESOLVED",
                "inflight": "MESH_ALREADY_INFLIGHT",
                "dropped": "MESH_TERMINAL_DROPPED",
                "gated_frustum": "MESH_FETCH_GATED_FRUSTUM",
                "gated_staging": "MESH_FETCH_GATED_STAGING",
                "gated_atlas": "MESH_FETCH_GATED_ATLAS",
                "not_eligible": "MESH_FETCH_NOT_ELIGIBLE",
            }.get(decisions[-1], "MESH_FETCH_DECISION_UNKNOWN")
        if ledger_events is not None:
            return "MESH_FETCH_INTENT_UNOBSERVED"
        return "MESH_FETCH_INTENT_UNOBSERVED"

    target_rows = []
    for target in targets:
        child_records = sorted(
            children[target.avatar_lid], key=lambda row: (row.frame, row.wall_ns)
        )
        child_by_checkpoint = [row for row in child_records if row.frame <= checkpoint]
        mesh_by_checkpoint = sorted({
            row.mesh_uuid for row in child_by_checkpoint if row.mesh_uuid is not None
        })
        mesh_full = sorted({row.mesh_uuid for row in child_records if row.mesh_uuid is not None})
        child_lids = sorted({row.local_id for row in child_records})
        child_probe_rows = [
            event for lid in child_lids for event in cached_events.get(lid, [])
        ]
        child_request_rows = [
            event for lid in child_lids for event in object_request_events.get(lid, [])
        ]
        child_probes_by_checkpoint = sum(
            event["frame"] <= checkpoint for event in child_probe_rows
        )
        child_requests_by_checkpoint = sum(
            event["frame"] <= checkpoint for event in child_request_rows
        )
        requested = sorted(mesh for mesh in mesh_full if mesh in mesh_requests_by_uuid)
        bundled = sorted({mesh for mesh in mesh_full if bundle_mesh_present(path, mesh)})
        target_urls = [
            request.url for request in http_requests
            if target.avatar_uuid in request.url
            and ("appearance" in request.url.lower() or "bake" in request.url.lower())
        ]
        mesh_states = {
            mesh: mesh_fetch_state(mesh, True) for mesh in mesh_by_checkpoint
        }
        mesh_lifecycle = {}
        for mesh in mesh_full:
            mesh_reqs = mesh_requests_by_uuid.get(mesh, [])
            mesh_lifecycle[mesh] = {
                "classification_at_checkpoint": mesh_fetch_state(mesh, True),
                "http_requests": [
                    {
                        "request_id": request.request_id,
                        "frame": request.frame,
                        "wall_ns": request.wall_ns,
                    }
                    for request in mesh_reqs
                ],
                "http_responses": [
                    {
                        "request_id": response.request_id,
                        "status": response.status,
                        "body_bytes": response.body_bytes,
                        "frame": response.frame,
                        "wall_ns": response.wall_ns,
                    }
                    for request in mesh_reqs
                    for response in responses_by_id.get(request.request_id, [])
                ],
                # These independent rows contain the population beside every
                # actual worker lifecycle event and no capability URL.
                "live_ledger_events": ledger_by_uuid.get(mesh, []),
                "present_in_bundle": bundle_mesh_present(path, mesh),
            }
        if not mesh_by_checkpoint:
            if child_requests_by_checkpoint:
                classification = "OBJECT_REQUESTED_NO_DESCRIPTOR_REPLY"
            elif child_probes_by_checkpoint and records["UDP_SEND"] > 0:
                classification = "OBJECT_PROBED_NEVER_REQUESTED"
            else:
                classification = "NO_CHILD_DESCRIPTOR_REQUEST_IMPOSSIBLE"
        elif len(set(mesh_states.values())) == 1:
            classification = next(iter(mesh_states.values()))
        else:
            classification = "MESH_DESCRIPTOR_PRESENT_MULTIPLE_STATES"
        roots = sorted(
            root_records[target.avatar_lid], key=lambda row: (row.frame, row.wall_ns)
        )
        first_mesh = next((row for row in child_records if row.mesh_uuid), None)
        census_row = (checkpoint_rows or {}).get(target.avatar_uuid, {})
        target_rows.append({
            "avatar_uuid": target.avatar_uuid,
            "avatar_lid": target.avatar_lid,
            "population_total_at_checkpoint": population_total,
            "distance_m_at_checkpoint": census_row.get("distance_m"),
            "ready_map_state_at_checkpoint": census_row.get("ready_map_state"),
            "classification_at_checkpoint": classification,
            "mesh_fetch_classification_by_uuid_at_checkpoint": mesh_states,
            "mesh_fetch_lifecycle_by_uuid": mesh_lifecycle,
            "root_object_records": len(roots),
            "root_object_records_by_checkpoint": sum(
                row.frame <= checkpoint for row in roots
            ),
            "root_first_frame": roots[0].frame if roots else None,
            "root_first_wall_ns": roots[0].wall_ns if roots else None,
            "appearance_messages": len(appearances[target.avatar_uuid]),
            "appearance_nonempty_te": sum(
                row["texture_entry_bytes"] > 0 for row in appearances[target.avatar_uuid]
            ),
            "appearance_nonempty_visual_params": sum(
                row["visual_param_bytes"] > 0 for row in appearances[target.avatar_uuid]
            ),
            "animation_messages": animations[target.avatar_uuid],
            "terse_records": terse[target.avatar_lid],
            "root_cached_probes": len(cached_events.get(target.avatar_lid, [])),
            "root_object_requests_sent": len(
                object_request_events.get(target.avatar_lid, [])
            ),
            "child_local_ids_full_capture": child_lids,
            "child_cached_probes_full_capture": len(child_probe_rows),
            "child_object_requests_sent_full_capture": len(child_request_rows),
            "child_cached_probe_events_full_capture": sorted(
                child_probe_rows, key=lambda event: (event["frame"], event["wall_ns"])
            ),
            "child_object_request_events_full_capture": sorted(
                child_request_rows,
                key=lambda event: (event["frame"], event["wall_ns"]),
            ),
            "child_cached_probes_by_checkpoint": child_probes_by_checkpoint,
            "child_object_requests_sent_by_checkpoint": child_requests_by_checkpoint,
            "child_object_records_by_checkpoint": len(child_by_checkpoint),
            "mesh_child_records_by_checkpoint": sum(
                row.mesh_uuid is not None for row in child_by_checkpoint
            ),
            "mesh_uuids_by_checkpoint": mesh_by_checkpoint,
            "child_object_records_full_capture": len(child_records),
            "mesh_child_records_full_capture": sum(
                row.mesh_uuid is not None for row in child_records
            ),
            "mesh_uuids_full_capture": mesh_full,
            "first_child_frame": child_records[0].frame if child_records else None,
            "first_mesh_child_frame": first_mesh.frame if first_mesh else None,
            "first_mesh_child_wall_ns": first_mesh.wall_ns if first_mesh else None,
            "mesh_descriptor_delay_ms_from_root": (
                round((first_mesh.wall_ns - roots[0].wall_ns) / 1_000_000, 3)
                if first_mesh is not None and roots else None
            ),
            "mesh_descriptor_ms_after_capture_frame_zero": (
                round(
                    (first_mesh.wall_ns - frame_markers[0]) / 1_000_000, 3
                )
                if first_mesh is not None and 0 in frame_markers else None
            ),
            "mesh_http_requested_full_capture": requested,
            "mesh_http_request_count_by_checkpoint": sum(
                request.frame <= checkpoint
                for mesh in mesh_full
                for request in mesh_requests_by_uuid.get(mesh, [])
            ),
            "mesh_present_in_bundle": bundled,
            "mesh_fetch_ledger_events_by_checkpoint": sum(
                event["render_frame"] <= checkpoint
                for mesh in mesh_full for event in ledger_by_uuid.get(mesh, [])
            ),
            "direct_appearance_or_bake_http_requests": len(target_urls),
        })

    classifications = Counter(
        row["classification_at_checkpoint"] for row in target_rows
    )
    mesh_by_checkpoint = [request for request in mesh_requests if request.frame <= checkpoint]
    mesh_full_success = [
        request for request in mesh_requests if request_has_success(request, False)
    ]
    mesh_checkpoint_success = [
        request for request in mesh_by_checkpoint if request_has_success(request, True)
    ]
    mesh_full_failed = [
        request for request in mesh_requests if request_has_failure(request, False)
    ]
    mesh_checkpoint_failed = [
        request for request in mesh_by_checkpoint if request_has_failure(request, True)
    ]
    return {
        "schema": "opengirl-nrpcap-avatar-fetch-audit-v0.3",
        "capture": str(path),
        "checkpoint_pcap_frame": checkpoint,
        "population_total_at_checkpoint": population_total,
        "target_count": len(targets),
        "classification_counts": dict(sorted(classifications.items())),
        "record_counts": dict(sorted(records.items())),
        "message_counts": dict(sorted(messages.items())),
        "transport_discrimination": {
            "udp_send_observable": records["UDP_SEND"] > 0,
            "mesh_fetch_ledger_observable": ledger_events is not None,
            "object_cached_probes_full_capture": sum(
                len(events) for events in cached_events.values()
            ),
            "object_cached_probes_by_checkpoint": sum(
                event["frame"] <= checkpoint
                for events in cached_events.values() for event in events
            ),
            "request_multiple_objects_datagrams_full_capture": messages[
                "UDP_SEND:Medium3"
            ],
            "object_request_ids_full_capture": sum(
                len(events) for events in object_request_events.values()
            ),
            "object_request_ids_by_checkpoint": sum(
                event["frame"] <= checkpoint
                for events in object_request_events.values() for event in events
            ),
            "mesh_http_requests_full_capture": len(mesh_requests),
            "mesh_http_requests_by_checkpoint": len(mesh_by_checkpoint),
            "mesh_http_successful_responses_full_capture": len(mesh_full_success),
            "mesh_http_successful_responses_by_checkpoint": len(
                mesh_checkpoint_success
            ),
            "mesh_http_failed_responses_full_capture": len(mesh_full_failed),
            "mesh_http_failed_responses_by_checkpoint": len(mesh_checkpoint_failed),
            "mesh_http_requests_without_response_full_capture": sum(
                not responses_by_id.get(request.request_id) for request in mesh_requests
            ),
            "mesh_fetch_ledger_events_full_capture": len(ledger_events or []),
            "mesh_fetch_ledger_population_values": sorted({
                event["population_total"] for event in ledger_events or []
            }),
        },
        "targets": target_rows,
        "parser_complete": True,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("capture", type=Path)
    parser.add_argument("--checkpoint", type=int, required=True)
    parser.add_argument("--target", action="append", type=target_from_text, default=[])
    parser.add_argument("--census-jsonl", type=Path)
    parser.add_argument(
        "--target-class",
        choices=("legacy-blank-unobserved", "no-rigged-body"),
        default="legacy-blank-unobserved",
        help="census population used as audit targets",
    )
    parser.add_argument(
        "--mesh-fetch-ledger",
        type=Path,
        help="independent live .meshfetch.jsonl sidecar",
    )
    parser.add_argument("--json", type=Path, dest="json_path")
    args = parser.parse_args()
    try:
        targets = list(args.target)
        population_total = None
        checkpoint_rows = None
        if args.census_jsonl:
            selection = load_census_targets(
                args.census_jsonl, args.checkpoint, args.target_class
            )
            targets.extend(selection.targets)
            population_total = selection.population_total
            if selection.checkpoint_record is not None:
                checkpoint_rows = {
                    row["avatar_uuid"]: row
                    for row in selection.checkpoint_record.get("avatars", [])
                }
        targets = sorted(set(targets), key=lambda target: target.avatar_lid)
        if not targets:
            raise AuditError("no targets selected")
        ledger_events = (
            load_mesh_fetch_ledger(args.mesh_fetch_ledger)
            if args.mesh_fetch_ledger else None
        )
        try:
            result = audit(
                args.capture,
                targets,
                args.checkpoint,
                population_total,
                checkpoint_rows,
                ledger_events,
            )
        except AuditError as exc:   # name the capture: the message alone says only what is wrong
            raise AuditError(f"{args.capture}: {exc}") from exc
    except (AuditError, OSError, json.JSONDecodeError) as exc:
        # str(OSError) doubles the backslashes of a Windows path; print the name as it is
        named = isinstance(exc, OSError) and exc.filename and exc.strerror
        print(f"nrpcap_avatar_audit: {f'{exc.filename}: {exc.strerror}' if named else exc}", file=sys.stderr)
        return 1
    encoded = json.dumps(result, indent=2, sort_keys=True)
    if args.json_path:
        args.json_path.write_text(encoded + "\n", encoding="utf-8")
    print(encoded)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
