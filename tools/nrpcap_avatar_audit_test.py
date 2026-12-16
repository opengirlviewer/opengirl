#!/usr/bin/env python3
"""Synthetic positive/negative controls for nrpcap_avatar_audit.py."""

from __future__ import annotations

import json
import os
import struct
import subprocess
import sys
import tempfile
import uuid


THIS_DIR = os.path.dirname(os.path.abspath(__file__))
AUDITOR = os.path.join(THIS_DIR, "nrpcap_avatar_audit.py")
LIST_TOOL = os.path.join(THIS_DIR, "nrpcap_list.py")
MAGIC = b"NRPCAP\x00\x00"
TARGET_UUID = uuid.UUID("11111111-2222-4333-8444-555555555555")
TARGET_LID = 12345
CHILD_UUID = uuid.UUID("aaaaaaaa-bbbb-4ccc-8ddd-eeeeeeeeeeee")
CHILD_LID = 12346
MESH_UUID = uuid.UUID("01234567-89ab-4cde-8f01-23456789abcd")


def packet_high(opcode: int, payload: bytes, sequence: int) -> bytes:
    return bytes([0]) + sequence.to_bytes(4, "big") + bytes([0, opcode]) + payload


def packet_low(opcode: int, payload: bytes, sequence: int) -> bytes:
    return (
        bytes([0])
        + sequence.to_bytes(4, "big")
        + bytes([0, 0xFF, 0xFF])
        + opcode.to_bytes(2, "big")
        + payload
    )


def packet_medium(opcode: int, payload: bytes, sequence: int) -> bytes:
    return (
        bytes([0])
        + sequence.to_bytes(4, "big")
        + bytes([0, 0xFF, opcode])
        + payload
    )


def compressed_blob(
    object_id: uuid.UUID,
    local_id: int,
    pcode: int,
    parent_id: int = 0,
    mesh_id: uuid.UUID | None = None,
) -> bytes:
    special = 0x20 if parent_id else 0
    fixed = b"".join([
        object_id.bytes,
        struct.pack("<I", local_id),
        bytes([pcode, 0]),
        struct.pack("<I", 0),
        bytes([3, 0]),
        struct.pack("<fff", 1.0, 1.0, 1.0),
        struct.pack("<fff", 10.0, 20.0, 30.0),
        struct.pack("<fff", 0.0, 0.0, 0.0),
        struct.pack("<I", special),
        uuid.UUID(int=0).bytes,
    ])
    assert len(fixed) == 84
    conditional = struct.pack("<I", parent_id) if parent_id else b""
    if mesh_id is None:
        extras = bytes([0])
    else:
        extras = (
            bytes([1])
            + struct.pack("<HI", 0x60, 17)
            + mesh_id.bytes
            + bytes([5])
        )
    path_profile = bytes(23)
    texture_entry = struct.pack("<I", 0)
    return fixed + conditional + extras + path_profile + texture_entry


def compressed_update(blobs: list[bytes]) -> bytes:
    payload = struct.pack("<QH", 1, 0) + bytes([len(blobs)])
    for blob in blobs:
        payload += struct.pack("<IH", 0, len(blob)) + blob
    return payload


def appearance() -> bytes:
    texture_entry = uuid.UUID("99999999-8888-4777-8666-555555555555").bytes
    visual_params = bytes([10, 20, 30])
    return (
        TARGET_UUID.bytes
        + bytes([0])
        + struct.pack("<H", len(texture_entry))
        + texture_entry
        + bytes([len(visual_params)])
        + visual_params
    )


def record(tag: int, sequence: int, wall_ns: int, subheader: bytes, payload: bytes) -> bytes:
    return (
        bytes([tag])
        + struct.pack("<IQH", sequence, wall_ns, len(subheader))
        + subheader
        + struct.pack("<I", len(payload))
        + payload
    )


def udp_record(tag: int, sequence: int, packet: bytes) -> bytes:
    return record(tag, sequence, sequence * 1_000_000, b"", packet)


def frame_marker(frame: int) -> bytes:
    return struct.pack("<BBIQ", 0xFF, 0, frame, frame * 1_000_000)


def cached_probe(local_id: int) -> bytes:
    return bytes(10) + bytes([1]) + struct.pack("<III", local_id, 0x1234, 0)


def request_multiple(local_id: int) -> bytes:
    return bytes(32) + bytes([1, 0]) + struct.pack("<I", local_id)


def write_capture(
    path: str,
    descriptor_frame: int | None,
    *,
    probe: bool = False,
    request_object: bool = False,
    http: str = "none",
    udp_observable: bool = True,
    sealed_plain: int | None = None,
) -> None:
    # sealed_plain: a sealed capture (header byte 25 bit0 + a key fingerprint; the mesh body is
    # nonce(12) || ciphertext(sealed_plain) || tag(16) with the sealed content-type parameter; the
    # bundle entry is <uuid>.mesh.bgs). The bytes are zeros: the readers need no key, only lengths.
    sealed = sealed_plain is not None
    root = compressed_blob(TARGET_UUID, TARGET_LID, 47)
    initial_blobs = [root]
    if descriptor_frame == 100:
        initial_blobs.append(
            compressed_blob(CHILD_UUID, CHILD_LID, 9, TARGET_LID, MESH_UUID)
        )
    parts = [
        MAGIC
        + struct.pack("<I", 1)
        + struct.pack("<Q", 1_700_000_000_000_000_000)
        + struct.pack("<I", 0)
        + (bytes([0, 0x01]) + bytes.fromhex("1a2b3c4d") + bytes(2) if sealed else bytes(8)),
        frame_marker(100),
        udp_record(0x00, 1, packet_high(13, compressed_update(initial_blobs), 1)),
        udp_record(0x00, 2, packet_low(158, appearance(), 2)),
        udp_record(0x00, 3, packet_high(20, TARGET_UUID.bytes + bytes([0]), 3)),
    ]
    if probe:
        parts.append(
            udp_record(0x00, 4, packet_high(14, cached_probe(CHILD_LID), 4))
        )
    if udp_observable:
        parts.append(udp_record(0x01, 1, packet_high(1, b"proof", 5)))
    if request_object:
        parts.append(
            udp_record(
                0x01, 2, packet_medium(3, request_multiple(CHILD_LID), 6)
            )
        )
    mesh_url = f"http://asset-cdn.example/?mesh_id={MESH_UUID}".encode("utf-8")
    http_subheader = struct.pack("<BIH", 0, 77, len(mesh_url)) + mesh_url
    if http in {"request", "success"}:
        parts.append(record(0x02, 1, 6_000_000, http_subheader, b""))
    if http == "success":
        ctype = b"application/vnd.ll.mesh" + (b"; x-bg-sealed=1" if sealed else b"")
        response_subheader = struct.pack("<HIH", 200, 77, len(ctype)) + ctype
        body = bytes(12 + sealed_plain + 16) if sealed else bytes(64)
        parts.append(
            record(0x03, 1, 7_000_000, response_subheader, body)
        )
    if descriptor_frame is not None and descriptor_frame != 100:
        child = compressed_blob(CHILD_UUID, CHILD_LID, 9, TARGET_LID, MESH_UUID)
        parts.extend([
            frame_marker(descriptor_frame),
            udp_record(0x00, 5, packet_high(13, compressed_update([child]), 7)),
        ])
    with open(path, "wb") as handle:
        handle.write(b"".join(parts))
    if descriptor_frame is not None:
        assets = path + ".assets"
        os.mkdir(assets)
        name = str(MESH_UUID) + (".mesh.bgs" if sealed else ".mesh")
        with open(os.path.join(assets, name), "wb") as handle:
            handle.write(b"mesh-positive-control")


def write_ledger(path: str, source: str, events: list[str]) -> None:
    rows = [{
        "record_type": "mesh_fetch_ledger_header",
        "schema": "opengirl-mesh-fetch-ledger-v1",
    }]
    rows.extend({
        "record_type": "mesh_fetch_event",
        "event": event,
        "mesh_uuid": str(MESH_UUID),
        "render_frame": 100,
        "population_total": 90,
        "attempt": 1,
        "source": source,
        "byte_count": 64 if event in {"reply_received", "ready"} else 0,
    } for event in events)
    with open(path, "w", encoding="utf-8") as handle:
        for row in rows:
            handle.write(json.dumps(row) + "\n")


def run_audit(path: str, ledger: str | None = None) -> dict:
    command = [
        sys.executable,
        AUDITOR,
        path,
        "--checkpoint",
        "600",
        "--target",
        f"{TARGET_UUID}:{TARGET_LID}",
    ]
    if ledger:
        command.extend(["--mesh-fetch-ledger", ledger])
    proc = subprocess.run(
        command,
        capture_output=True,
        text=True,
    )
    if proc.returncode != 0:
        raise AssertionError(f"auditor failed: {proc.stderr}")
    return json.loads(proc.stdout)


def main() -> int:
    with tempfile.TemporaryDirectory() as temp_dir:
        cases = {
            "no_descriptor": dict(descriptor_frame=None),
            "probe_no_send": dict(descriptor_frame=700, probe=True),
            "object_no_reply": dict(
                descriptor_frame=700, probe=True, request_object=True
            ),
            "mesh_no_reply": dict(descriptor_frame=100, http="request"),
            "mesh_success": dict(descriptor_frame=100, http="success"),
            "bundle_no_http": dict(descriptor_frame=100),
            # sealed: 64 B plaintext is stored as 92 B. sealed_short stores 8 B as 36 B, which a
            # reader ignoring the seal would count as a usable (>= 32 B) mesh reply.
            "sealed_success": dict(descriptor_frame=100, http="success", sealed_plain=64),
            "sealed_short": dict(descriptor_frame=100, http="success", sealed_plain=8),
        }
        results = {}
        for name, kwargs in cases.items():
            capture_path = os.path.join(temp_dir, name + ".nrpcap")
            write_capture(capture_path, **kwargs)
            results[name] = run_audit(capture_path)

        assert results["no_descriptor"]["classification_counts"] == {
            "NO_CHILD_DESCRIPTOR_REQUEST_IMPOSSIBLE": 1
        }
        assert results["probe_no_send"]["classification_counts"] == {
            "OBJECT_PROBED_NEVER_REQUESTED": 1
        }
        assert results["object_no_reply"]["classification_counts"] == {
            "OBJECT_REQUESTED_NO_DESCRIPTOR_REPLY": 1
        }
        assert results["mesh_no_reply"]["classification_counts"] == {
            "MESH_FETCH_ISSUED_NO_REPLY": 1
        }
        assert results["mesh_success"]["classification_counts"] == {
            "MESH_FETCH_REPLY_RECORDED": 1
        }
        assert results["bundle_no_http"]["classification_counts"] == {
            "MESH_FETCH_INTENT_UNOBSERVED": 1
        }

        local_path = os.path.join(temp_dir, "local.meshfetch.jsonl")
        write_ledger(local_path, "disk", ["issued", "reply_received"])
        local = run_audit(
            os.path.join(temp_dir, "bundle_no_http.nrpcap"), local_path
        )
        assert local["classification_counts"] == {"MESH_AVAILABLE_LOCAL": 1}
        local_lifecycle = local["targets"][0]["mesh_fetch_lifecycle_by_uuid"][
            str(MESH_UUID)
        ]
        assert [event["population_total"] for event in local_lifecycle[
            "live_ledger_events"
        ]] == [90, 90]

        omitted_path = os.path.join(temp_dir, "omitted.meshfetch.jsonl")
        write_ledger(omitted_path, "http", ["issued", "reply_received"])
        omitted = run_audit(
            os.path.join(temp_dir, "bundle_no_http.nrpcap"), omitted_path
        )
        assert omitted["classification_counts"] == {
            "MESH_FETCH_REPLY_NOT_RECORDED": 1
        }

        gated_path = os.path.join(temp_dir, "gated.meshfetch.jsonl")
        write_ledger(gated_path, "unknown", ["decision_gated_atlas"])
        gated = run_audit(
            os.path.join(temp_dir, "bundle_no_http.nrpcap"), gated_path
        )
        assert gated["classification_counts"] == {"MESH_FETCH_GATED_ATLAS": 1}

        header_only_path = os.path.join(temp_dir, "header-only.meshfetch.jsonl")
        write_ledger(header_only_path, "unknown", [])
        header_only = run_audit(
            os.path.join(temp_dir, "bundle_no_http.nrpcap"), header_only_path
        )
        assert header_only["classification_counts"] == {
            "MESH_FETCH_INTENT_UNOBSERVED": 1
        }
        assert header_only["transport_discrimination"][
            "mesh_fetch_ledger_observable"
        ] is True

        success = results["mesh_success"]
        success_row = success["targets"][0]
        assert success_row["mesh_uuids_by_checkpoint"] == [str(MESH_UUID)]
        assert success_row["appearance_nonempty_te"] == 1
        assert success_row["appearance_nonempty_visual_params"] == 1
        assert success_row["animation_messages"] == 1
        assert success["transport_discrimination"][
            "mesh_http_successful_responses_by_checkpoint"
        ] == 1
        assert success_row["mesh_fetch_lifecycle_by_uuid"][str(MESH_UUID)][
            "http_responses"
        ][0]["body_bytes"] == 64

        listed = subprocess.run(
            [
                sys.executable,
                LIST_TOOL,
                os.path.join(temp_dir, "object_no_reply.nrpcap"),
                "--summary",
            ],
            capture_output=True,
            text=True,
            check=True,
        ).stdout
        assert "UDP_RECV              5" in listed
        assert "UDP_SEND              2" in listed

        sealed = results["sealed_success"]
        sealed_mesh = sealed["targets"][0]["mesh_fetch_lifecycle_by_uuid"][str(MESH_UUID)]
        assert sealed["classification_counts"] == {"MESH_FETCH_REPLY_RECORDED": 1}
        assert sealed_mesh["http_responses"][0]["body_bytes"] == 64
        assert sealed_mesh["present_in_bundle"] is True
        assert results["sealed_short"]["classification_counts"] == {"MESH_FETCH_FAILED": 1}
        assert results["sealed_short"]["targets"][0]["mesh_fetch_lifecycle_by_uuid"][
            str(MESH_UUID)
        ]["http_responses"][0]["body_bytes"] == 8
        sealed_path = os.path.join(temp_dir, "sealed_success.nrpcap")
        listed_sealed = subprocess.run(
            [sys.executable, LIST_TOOL, sealed_path, "--summary"],
            capture_output=True, text=True, check=True,
        ).stdout
        assert "sealed to the recording PC (key fp 1a2b3c4d); 1 sealed responses, 64 B" in listed_sealed
        records_sealed = subprocess.run(
            [sys.executable, LIST_TOOL, sealed_path, "--records"],
            capture_output=True, text=True, check=True,
        ).stdout
        assert "ctype='application/vnd.ll.mesh' body=     64B sealed" in records_sealed
        # the marker without the header flag reads as today (SEAL_SPEC r1 section 5: both are required)
        plain_path = os.path.join(temp_dir, "marker_only.nrpcap")
        with open(sealed_path, "rb") as handle:
            raw = bytearray(handle.read())
        raw[25] = 0
        with open(plain_path, "wb") as handle:
            handle.write(raw)
        assert run_audit(plain_path)["targets"][0]["mesh_fetch_lifecycle_by_uuid"][
            str(MESH_UUID)
        ]["http_responses"][0]["body_bytes"] == 92
    print("PASS: nrpcap avatar request/fetch discriminator controls (incl. sealed bodies)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
