#!/usr/bin/env python3
"""Strict M31 event/evidence reducer.

Phase 0 deliberately uses only the Python standard library.  The reducer does
not launch the viewer and does not infer success from prose: a PASS requires a
non-empty checklist, one result per required check, terminal suite events, and
an evidence index whose paths, sizes, and SHA-256 values all validate.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import sys
import tempfile
from dataclasses import dataclass
from pathlib import Path, PurePosixPath
from typing import Any, Iterable, Mapping, Sequence


EVENT_SCHEMA = "m31-event/v1"
VERDICT_SCHEMA = "m31-verdict/v1"
INDEX_SCHEMA = "m31-evidence-index/v1"
INPUT_SCHEMA = "m31-reduce-input/v1"

# Stable public API from M31 design section 10.2.  Ordering is intentional and
# is also asserted by the synthetic self-test.
FAILURE_CLASSES: tuple[str, ...] = (
    "BUILD",
    "HARNESS_PREREQ",
    "PROVENANCE",
    "REGISTRY_COVERAGE",
    "REGISTRY_BEHAVIOR",
    "PANEL_MANIFEST",
    "PANEL_ENVIRONMENT",
    "PANEL_LIFECYCLE",
    "ATTACH_INVENTORY_STUCK",
    "ATTACH_NOT_COMMITTED",
    "HUD_VANISHED",
    "SELF_PRESENCE_PREREQ",
    "PRESENCE_TAIL",
    "TP_SPLASH_ABSENT",
    "TP_SPLASH_EARLY_CLOSE",
    "TP_SPLASH_PROGRESS",
    "TP_SPLASH_STUCK",
    "AUDIO_CONFIG",
    "AUDIO_STREAM",
    "AUDIO_SILENT",
    "AUDIO_RESPAWN",
    "OBJECT_ID",
    "TIMEOUT_OR_CRASH",
)

PREREQUISITE_FAILURES = {"BUILD", "HARNESS_PREREQ", "PROVENANCE"}
EVENT_SOURCES = {"render", "splash-thread", "audio-worker", "runner"}
SHA256_RE = re.compile(r"^[0-9a-f]{64}$")


class DuplicateKeyError(ValueError):
    pass


class ReductionError(Exception):
    def __init__(self, failure_class: str, reason: str) -> None:
        super().__init__(reason)
        self.failure_class = failure_class
        self.reason = reason


@dataclass(frozen=True)
class IndexedEvidence:
    relative_path: str
    size: int
    sha256: str
    producer: str
    consuming_checks: tuple[str, ...]


def _reject_duplicate_keys(pairs: list[tuple[str, Any]]) -> dict[str, Any]:
    result: dict[str, Any] = {}
    for key, value in pairs:
        if key in result:
            raise DuplicateKeyError(f"duplicate JSON key: {key}")
        result[key] = value
    return result


def _load_json_text(text: str, label: str) -> Any:
    try:
        return json.loads(text, object_pairs_hook=_reject_duplicate_keys)
    except (json.JSONDecodeError, DuplicateKeyError) as exc:
        raise ReductionError("PROVENANCE", f"{label}: malformed JSON: {exc}") from exc


def _load_json_file(path: Path, label: str) -> Any:
    try:
        text = path.read_text(encoding="utf-8")
    except (OSError, UnicodeError) as exc:
        raise ReductionError("PROVENANCE", f"{label}: cannot read: {exc}") from exc
    return _load_json_text(text, label)


def _is_int(value: Any) -> bool:
    return isinstance(value, int) and not isinstance(value, bool)


def _expect_object(value: Any, label: str) -> dict[str, Any]:
    if not isinstance(value, dict):
        raise ReductionError("PROVENANCE", f"{label}: expected object")
    return value


def _expect_exact_keys(value: Mapping[str, Any], keys: set[str], label: str) -> None:
    actual = set(value)
    if actual != keys:
        missing = sorted(keys - actual)
        extra = sorted(actual - keys)
        raise ReductionError(
            "PROVENANCE",
            f"{label}: key mismatch missing={missing} extra={extra}",
        )


def _expect_nonempty_string(value: Any, label: str) -> str:
    if not isinstance(value, str) or not value:
        raise ReductionError("PROVENANCE", f"{label}: expected non-empty string")
    return value


def _expect_string_list(value: Any, label: str, *, nonempty: bool = True) -> list[str]:
    if not isinstance(value, list) or (nonempty and not value):
        raise ReductionError("PROVENANCE", f"{label}: expected non-empty string array")
    if any(not isinstance(item, str) or not item for item in value):
        raise ReductionError("PROVENANCE", f"{label}: contains a non-string or empty item")
    if len(set(value)) != len(value):
        raise ReductionError("PROVENANCE", f"{label}: contains duplicates")
    return list(value)


def canonical_relative_path(raw: Any, label: str) -> str:
    path_text = _expect_nonempty_string(raw, label)
    if "\\" in path_text:
        raise ReductionError("PROVENANCE", f"{label}: backslashes are not canonical")
    posix = PurePosixPath(path_text)
    if posix.is_absolute() or path_text.startswith("/"):
        raise ReductionError("PROVENANCE", f"{label}: absolute path is forbidden")
    if any(part in {"", ".", ".."} for part in posix.parts):
        raise ReductionError("PROVENANCE", f"{label}: traversal or dot component is forbidden")
    if str(posix) != path_text:
        raise ReductionError("PROVENANCE", f"{label}: path is not canonical")
    return path_text


def resolve_evidence_path(root: Path, relative_path: str, label: str) -> Path:
    root_resolved = root.resolve(strict=True)
    candidate = (root_resolved / Path(*PurePosixPath(relative_path).parts)).resolve(strict=False)
    try:
        candidate.relative_to(root_resolved)
    except ValueError as exc:
        raise ReductionError("PROVENANCE", f"{label}: resolves outside evidence root") from exc
    return candidate


def stable_sha256(path: Path, expected_size: int, label: str) -> str:
    digest = hashlib.sha256()
    try:
        path_before = path.stat()
        with path.open("rb") as handle:
            before = os.fstat(handle.fileno())
            while True:
                chunk = handle.read(1024 * 1024)
                if not chunk:
                    break
                digest.update(chunk)
            after = os.fstat(handle.fileno())
        path_after = path.stat()
    except OSError as exc:
        raise ReductionError("PROVENANCE", f"{label}: cannot hash: {exc}") from exc
    def identity(stat: os.stat_result) -> tuple[int, int, int, int]:
        return (stat.st_dev, stat.st_ino, stat.st_size, stat.st_mtime_ns)

    if not (identity(path_before) == identity(before) == identity(after) == identity(path_after)):
        raise ReductionError("PROVENANCE", f"{label}: file changed during reduction")
    if after.st_size != expected_size:
        raise ReductionError(
            "PROVENANCE",
            f"{label}: size mismatch expected={expected_size} observed={after.st_size}",
        )
    return digest.hexdigest()


def validate_evidence_index(root: Path, relative_path: str) -> dict[str, IndexedEvidence]:
    index_rel = canonical_relative_path(relative_path, "input.evidence_index")
    index_path = resolve_evidence_path(root, index_rel, "input.evidence_index")
    index = _expect_object(_load_json_file(index_path, index_rel), index_rel)
    _expect_exact_keys(index, {"schema", "entries"}, index_rel)
    if index["schema"] != INDEX_SCHEMA:
        raise ReductionError("PROVENANCE", f"{index_rel}: unknown schema {index['schema']!r}")
    entries = index["entries"]
    if not isinstance(entries, list) or not entries:
        raise ReductionError("PROVENANCE", f"{index_rel}.entries: must be non-empty")

    validated: dict[str, IndexedEvidence] = {}
    for offset, raw_entry in enumerate(entries):
        label = f"{index_rel}.entries[{offset}]"
        entry = _expect_object(raw_entry, label)
        _expect_exact_keys(
            entry,
            {"path", "bytes", "sha256", "producer", "consuming_checks"},
            label,
        )
        rel = canonical_relative_path(entry["path"], f"{label}.path")
        if rel in validated:
            raise ReductionError("PROVENANCE", f"{label}.path: duplicate indexed path {rel}")
        size = entry["bytes"]
        if not _is_int(size) or size < 0:
            raise ReductionError("PROVENANCE", f"{label}.bytes: expected non-negative integer")
        expected_hash = entry["sha256"]
        if not isinstance(expected_hash, str) or not SHA256_RE.fullmatch(expected_hash):
            raise ReductionError("PROVENANCE", f"{label}.sha256: expected lowercase SHA-256")
        producer = _expect_nonempty_string(entry["producer"], f"{label}.producer")
        consumers = _expect_string_list(entry["consuming_checks"], f"{label}.consuming_checks")
        evidence_path = resolve_evidence_path(root, rel, f"{label}.path")
        if not evidence_path.is_file():
            raise ReductionError("PROVENANCE", f"{label}.path: evidence file is absent: {rel}")
        observed_hash = stable_sha256(evidence_path, size, rel)
        if observed_hash != expected_hash:
            raise ReductionError(
                "PROVENANCE",
                f"{label}.sha256: hash mismatch expected={expected_hash} observed={observed_hash}",
            )
        validated[rel] = IndexedEvidence(
            relative_path=rel,
            size=size,
            sha256=expected_hash,
            producer=producer,
            consuming_checks=tuple(consumers),
        )
    return validated


def validate_event(raw: Any, label: str) -> dict[str, Any]:
    event = _expect_object(raw, label)
    _expect_exact_keys(
        event,
        {"schema", "seq", "frame", "virtual_ms", "suite", "step", "kind", "payload", "source"},
        label,
    )
    if event["schema"] != EVENT_SCHEMA:
        raise ReductionError("PROVENANCE", f"{label}: unknown event schema {event['schema']!r}")
    if not _is_int(event["seq"]) or event["seq"] < 0:
        raise ReductionError("PROVENANCE", f"{label}.seq: expected non-negative integer")
    frame = event["frame"]
    if frame is not None and (not _is_int(frame) or frame < 0):
        raise ReductionError("PROVENANCE", f"{label}.frame: expected null or non-negative integer")
    if not _is_int(event["virtual_ms"]) or event["virtual_ms"] < 0:
        raise ReductionError("PROVENANCE", f"{label}.virtual_ms: expected non-negative integer")
    for field in ("suite", "step", "kind"):
        _expect_nonempty_string(event[field], f"{label}.{field}")
    if not isinstance(event["payload"], dict):
        raise ReductionError("PROVENANCE", f"{label}.payload: expected object")
    if event["source"] not in EVENT_SOURCES:
        raise ReductionError("PROVENANCE", f"{label}.source: unknown source {event['source']!r}")
    return event


def _read_event_stream(root: Path, relative_path: str) -> list[dict[str, Any]]:
    event_path = resolve_evidence_path(root, relative_path, f"event stream {relative_path}")
    try:
        lines = event_path.read_text(encoding="utf-8").splitlines()
    except (OSError, UnicodeError) as exc:
        raise ReductionError("PROVENANCE", f"{relative_path}: cannot read event stream: {exc}") from exc
    if not lines:
        raise ReductionError("PROVENANCE", f"{relative_path}: empty event stream")
    events: list[dict[str, Any]] = []
    previous_seq: int | None = None
    for number, line in enumerate(lines, start=1):
        label = f"{relative_path}:{number}"
        if not line.strip():
            raise ReductionError("PROVENANCE", f"{label}: blank JSONL record")
        event = validate_event(_load_json_text(line, label), label)
        seq = event["seq"]
        if previous_seq is not None and seq <= previous_seq:
            relation = "duplicate" if seq == previous_seq else "out-of-order"
            raise ReductionError(
                "PROVENANCE",
                f"{label}.seq: {relation} sequence value {seq} after {previous_seq}",
            )
        previous_seq = seq
        events.append(event)
    return events


def _validate_input(raw: Any) -> dict[str, Any]:
    plan = _expect_object(raw, "input")
    _expect_exact_keys(
        plan,
        {"schema", "mode", "build", "required_checks", "event_streams", "evidence_index"},
        "input",
    )
    if plan["schema"] != INPUT_SCHEMA:
        raise ReductionError("HARNESS_PREREQ", f"input: unknown schema {plan['schema']!r}")
    if plan["mode"] not in {"advisory", "required"}:
        raise ReductionError("HARNESS_PREREQ", f"input.mode: unknown mode {plan['mode']!r}")
    build = _expect_object(plan["build"], "input.build")
    build_keys = {"git_sha", "branch", "exe_sha256", "dll_sha256", "fixture_lock_sha256"}
    _expect_exact_keys(build, build_keys, "input.build")
    for key in sorted(build_keys):
        _expect_nonempty_string(build[key], f"input.build.{key}")
    plan["required_checks"] = _expect_string_list(plan["required_checks"], "input.required_checks")
    plan["event_streams"] = _expect_string_list(plan["event_streams"], "input.event_streams")
    plan["event_streams"] = [
        canonical_relative_path(path, f"input.event_streams[{index}]")
        for index, path in enumerate(plan["event_streams"])
    ]
    plan["evidence_index"] = canonical_relative_path(plan["evidence_index"], "input.evidence_index")
    return plan


def _validate_check_payload(
    payload: Mapping[str, Any],
    label: str,
    indexed: Mapping[str, IndexedEvidence],
) -> tuple[dict[str, Any], str | None]:
    allowed = {"id", "result", "reason", "evidence", "failure_class"}
    required = {"id", "result", "reason", "evidence"}
    actual = set(payload)
    if not required.issubset(actual) or not actual.issubset(allowed):
        raise ReductionError(
            "PROVENANCE",
            f"{label}.payload: key mismatch missing={sorted(required - actual)} extra={sorted(actual - allowed)}",
        )
    check_id = _expect_nonempty_string(payload["id"], f"{label}.payload.id")
    result = payload["result"]
    if result not in {"PASS", "FAIL"}:
        raise ReductionError("PROVENANCE", f"{label}.payload.result: expected PASS or FAIL")
    reason = payload["reason"]
    if not isinstance(reason, str):
        raise ReductionError("PROVENANCE", f"{label}.payload.reason: expected string")
    evidence = _expect_string_list(payload["evidence"], f"{label}.payload.evidence")
    evidence = [canonical_relative_path(path, f"{label}.payload.evidence") for path in evidence]
    for path in evidence:
        indexed_entry = indexed.get(path)
        if indexed_entry is None:
            raise ReductionError("PROVENANCE", f"{label}: check evidence is not indexed: {path}")
        if check_id not in indexed_entry.consuming_checks:
            raise ReductionError(
                "PROVENANCE",
                f"{label}: index does not name {check_id} as a consumer of {path}",
            )
    failure_class = payload.get("failure_class")
    if result == "PASS":
        if failure_class is not None:
            raise ReductionError("PROVENANCE", f"{label}: PASS check carries a failure class")
        failure_class = None
    else:
        if failure_class not in FAILURE_CLASSES:
            raise ReductionError("PROVENANCE", f"{label}: unknown failure class {failure_class!r}")
    return (
        {"id": check_id, "result": result, "reason": reason, "evidence": evidence},
        failure_class,
    )


def reduce_events(
    root: Path,
    streams: Sequence[str],
    required_checks: Sequence[str],
    indexed: Mapping[str, IndexedEvidence],
) -> tuple[list[dict[str, Any]], list[str], str | None]:
    checks: list[dict[str, Any]] = []
    check_classes: list[str | None] = []
    seen_check_ids: set[str] = set()
    seen_suites: set[str] = set()
    terminal_suites: dict[str, str] = {}
    failed_checks_by_suite: dict[str, bool] = {}

    for stream in streams:
        if stream not in indexed:
            raise ReductionError("PROVENANCE", f"event stream is not indexed: {stream}")
        for event in _read_event_stream(root, stream):
            label = f"{stream}:seq={event['seq']}"
            suite = event["suite"]
            seen_suites.add(suite)
            if suite in terminal_suites:
                raise ReductionError("PROVENANCE", f"{label}: event appears after suite terminal")
            kind = event["kind"]
            payload = event["payload"]
            if kind == "check_result":
                check, failure_class = _validate_check_payload(payload, label, indexed)
                if check["id"] in seen_check_ids:
                    raise ReductionError("PROVENANCE", f"{label}: duplicate check result {check['id']}")
                seen_check_ids.add(check["id"])
                checks.append(check)
                check_classes.append(failure_class)
                failed_checks_by_suite[suite] = (
                    failed_checks_by_suite.get(suite, False) or check["result"] == "FAIL"
                )
            elif kind == "suite_terminal":
                allowed = {"result"}
                if set(payload) != allowed or payload.get("result") not in {"PASS", "FAIL"}:
                    raise ReductionError("PROVENANCE", f"{label}: malformed suite terminal payload")
                terminal_suites[suite] = payload["result"]

    if not seen_suites:
        raise ReductionError("PROVENANCE", "no suites were observed")
    missing_terminals = sorted(seen_suites - set(terminal_suites))
    if missing_terminals:
        raise ReductionError(
            "TIMEOUT_OR_CRASH",
            f"missing terminal event for suite(s): {', '.join(missing_terminals)}",
        )
    if not checks:
        raise ReductionError("PROVENANCE", "no check results were observed")

    missing_checks = [check_id for check_id in required_checks if check_id not in seen_check_ids]
    if missing_checks:
        raise ReductionError(
            "PROVENANCE",
            f"required check result absent: {', '.join(missing_checks)}",
        )

    failures = [check["id"] for check in checks if check["result"] == "FAIL"]
    for suite, terminal_result in terminal_suites.items():
        suite_failed = failed_checks_by_suite.get(suite, False)
        if (terminal_result == "FAIL") != suite_failed:
            raise ReductionError(
                "PROVENANCE",
                f"suite terminal result disagrees with check results: {suite}",
            )
    first_failure_class = next(
        (klass for check, klass in zip(checks, check_classes) if check["result"] == "FAIL"),
        None,
    )
    return checks, failures, first_failure_class


def _fallback_build(raw_plan: Any) -> dict[str, str]:
    unknown = {
        "git_sha": "unknown",
        "branch": "unknown",
        "exe_sha256": "unknown",
        "dll_sha256": "unknown",
        "fixture_lock_sha256": "unknown",
    }
    if not isinstance(raw_plan, dict) or not isinstance(raw_plan.get("build"), dict):
        return unknown
    return {
        key: value if isinstance(value := raw_plan["build"].get(key), str) and value else "unknown"
        for key in unknown
    }


def _error_verdict(raw_plan: Any, evidence_index: str, error: ReductionError) -> dict[str, Any]:
    mode = raw_plan.get("mode") if isinstance(raw_plan, dict) else None
    if mode not in {"advisory", "required"}:
        mode = "required"
    check_id = "V1.REDUCER"
    return {
        "schema": VERDICT_SCHEMA,
        "mode": mode,
        "result": "FAIL",
        "failure_class": error.failure_class,
        "build": _fallback_build(raw_plan),
        "checks": [
            {
                "id": check_id,
                "result": "FAIL",
                "reason": error.reason,
                "evidence": [evidence_index],
            }
        ],
        "failures": [check_id],
        "evidence_index": evidence_index,
    }


def reduce_gate(root: Path, raw_plan: Any) -> dict[str, Any]:
    evidence_index = "evidence_index.json"
    if isinstance(raw_plan, dict) and isinstance(raw_plan.get("evidence_index"), str):
        evidence_index = raw_plan["evidence_index"]
    try:
        plan = _validate_input(raw_plan)
        evidence_index = plan["evidence_index"]
        indexed = validate_evidence_index(root, evidence_index)
        checks, failures, first_failure_class = reduce_events(
            root,
            plan["event_streams"],
            plan["required_checks"],
            indexed,
        )
        result = "FAIL" if failures else "PASS"
        return {
            "schema": VERDICT_SCHEMA,
            "mode": plan["mode"],
            "result": result,
            "failure_class": first_failure_class,
            "build": plan["build"],
            "checks": checks,
            "failures": failures,
            "evidence_index": evidence_index,
        }
    except ReductionError as error:
        return _error_verdict(raw_plan, evidence_index, error)


def verdict_exit_code(verdict: Mapping[str, Any]) -> int:
    if verdict.get("result") == "PASS":
        return 0
    failure_class = verdict.get("failure_class")
    if failure_class == "TIMEOUT_OR_CRASH":
        return 12
    if failure_class in PREREQUISITE_FAILURES:
        return 11
    return 10


def write_json_atomic(path: Path, value: Any) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    encoded = json.dumps(value, sort_keys=True, separators=(",", ":"), ensure_ascii=False) + "\n"
    handle = tempfile.NamedTemporaryFile(
        mode="w",
        encoding="utf-8",
        newline="\n",
        delete=False,
        dir=path.parent,
        prefix=f".{path.name}.",
        suffix=".tmp",
    )
    temp_path = Path(handle.name)
    try:
        with handle:
            handle.write(encoded)
            handle.flush()
            os.fsync(handle.fileno())
        os.replace(temp_path, path)
    except BaseException:
        try:
            temp_path.unlink()
        except OSError:
            pass
        raise


def _parse_args(argv: Sequence[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description="Reduce strict M31 JSONL evidence")
    parser.add_argument("--evidence-root", required=True, type=Path)
    parser.add_argument("--input", required=True, type=Path, help="m31-reduce-input/v1 JSON")
    parser.add_argument("--output", type=Path, help="verdict path (default: <root>/verdict.json)")
    return parser.parse_args(argv)


def main(argv: Sequence[str] | None = None) -> int:
    args = _parse_args(sys.argv[1:] if argv is None else argv)
    raw_plan: Any
    try:
        raw_plan = _load_json_file(args.input, str(args.input))
    except ReductionError as error:
        raw_plan = {}
        verdict = _error_verdict(raw_plan, "evidence_index.json", error)
    else:
        try:
            root = args.evidence_root.resolve(strict=True)
            if not root.is_dir():
                raise OSError("evidence root is not a directory")
        except OSError as exc:
            error = ReductionError("HARNESS_PREREQ", f"invalid evidence root: {exc}")
            verdict = _error_verdict(raw_plan, "evidence_index.json", error)
        else:
            verdict = reduce_gate(root, raw_plan)

    output = args.output if args.output is not None else args.evidence_root / "verdict.json"
    write_json_atomic(output, verdict)
    evidence_display = output.as_posix()
    print(
        f"M31_GATE {verdict['result']} class={verdict['failure_class'] or 'NONE'} "
        f"evidence={evidence_display}"
    )
    return verdict_exit_code(verdict)


if __name__ == "__main__":
    raise SystemExit(main())
