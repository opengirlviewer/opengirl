#!/usr/bin/env python3
"""Synthetic phase-0 controls for tools/m31_reduce.py."""

from __future__ import annotations

import copy
import hashlib
import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path
from typing import Any, Callable


REPO = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("m31_reduce", REPO / "tools" / "m31_reduce.py")
if SPEC is None or SPEC.loader is None:
    raise RuntimeError("cannot load tools/m31_reduce.py")
m31_reduce = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = m31_reduce
SPEC.loader.exec_module(m31_reduce)


CHECK_ID = "V1.SYNTHETIC"
EVENT_PATH = "synthetic/events.jsonl"
INDEX_PATH = "evidence_index.json"


def event(seq: int, kind: str, payload: dict[str, Any]) -> dict[str, Any]:
    return {
        "schema": "m31-event/v1",
        "seq": seq,
        "frame": None,
        "virtual_ms": seq,
        "suite": "synthetic",
        "step": f"synthetic.{seq}",
        "kind": kind,
        "payload": payload,
        "source": "runner",
    }


def pass_events() -> list[dict[str, Any]]:
    return [
        event(
            1,
            "check_result",
            {
                "id": CHECK_ID,
                "result": "PASS",
                "reason": "synthetic positive",
                "evidence": [EVENT_PATH],
            },
        ),
        event(2, "suite_terminal", {"result": "PASS"}),
    ]


def plan(required_checks: list[str] | None = None) -> dict[str, Any]:
    return {
        "schema": "m31-reduce-input/v1",
        "mode": "required",
        "build": {
            "git_sha": "synthetic-sha",
            "branch": "synthetic-branch",
            "exe_sha256": "phase01-no-viewer",
            "dll_sha256": "phase01-no-viewer",
            "fixture_lock_sha256": "synthetic-fixture",
        },
        "required_checks": [CHECK_ID] if required_checks is None else required_checks,
        "event_streams": [EVENT_PATH],
        "evidence_index": INDEX_PATH,
    }


class SyntheticRun:
    def __init__(self) -> None:
        self.temp = tempfile.TemporaryDirectory(prefix="m31_reduce_")
        self.root = Path(self.temp.name)
        self.events = pass_events()
        self.raw_lines: list[str] | None = None
        self.plan = plan()
        self.index_mutator: Callable[[dict[str, Any]], None] | None = None

    def close(self) -> None:
        self.temp.cleanup()

    def write(self) -> None:
        event_file = self.root / EVENT_PATH
        event_file.parent.mkdir(parents=True, exist_ok=True)
        if self.raw_lines is None:
            lines = [json.dumps(item, sort_keys=True, separators=(",", ":")) for item in self.events]
        else:
            lines = self.raw_lines
        event_file.write_text("\n".join(lines) + "\n", encoding="utf-8", newline="\n")
        data = event_file.read_bytes()
        index = {
            "schema": "m31-evidence-index/v1",
            "entries": [
                {
                    "path": EVENT_PATH,
                    "bytes": len(data),
                    "sha256": hashlib.sha256(data).hexdigest(),
                    "producer": "synthetic",
                    "consuming_checks": [CHECK_ID],
                }
            ],
        }
        if self.index_mutator is not None:
            self.index_mutator(index)
        (self.root / INDEX_PATH).write_text(
            json.dumps(index, sort_keys=True, separators=(",", ":")) + "\n",
            encoding="utf-8",
            newline="\n",
        )

    def reduce(self) -> dict[str, Any]:
        self.write()
        return m31_reduce.reduce_gate(self.root, self.plan)


class ReducerSyntheticTests(unittest.TestCase):
    def run_fault(self, name: str, mutate: Callable[[SyntheticRun], None], expected: str) -> None:
        run = SyntheticRun()
        self.addCleanup(run.close)
        mutate(run)
        verdict = run.reduce()
        observed = verdict["failure_class"]
        print(f"NEGCTL fault={name} observed={observed}")
        self.assertEqual("FAIL", verdict["result"])
        self.assertEqual(expected, observed)
        self.assertTrue(verdict["failures"], "a malformed run must never become an empty PASS")

    def test_valid_pass_is_nonempty(self) -> None:
        run = SyntheticRun()
        self.addCleanup(run.close)
        verdict = run.reduce()
        self.assertEqual("PASS", verdict["result"])
        self.assertIsNone(verdict["failure_class"])
        self.assertEqual([CHECK_ID], [check["id"] for check in verdict["checks"]])
        self.assertEqual([], verdict["failures"])

    def test_negative_control_matrix(self) -> None:
        def malformed_json(run: SyntheticRun) -> None:
            run.raw_lines = ["{not-json", json.dumps(run.events[1])]

        def duplicate_json_key(run: SyntheticRun) -> None:
            first = json.dumps(run.events[0], sort_keys=True)
            run.raw_lines = [first.replace('"seq": 1', '"seq": 1, "seq": 1'), json.dumps(run.events[1])]

        def missing_field(run: SyntheticRun) -> None:
            del run.events[0]["source"]

        def wrong_schema(run: SyntheticRun) -> None:
            run.events[0]["schema"] = "m31-event/v0"

        def duplicate_seq(run: SyntheticRun) -> None:
            run.events[1]["seq"] = run.events[0]["seq"]

        def out_of_order(run: SyntheticRun) -> None:
            run.events[0]["seq"] = 2
            run.events[1]["seq"] = 1

        def missing_terminal(run: SyntheticRun) -> None:
            run.events = run.events[:1]

        def after_terminal(run: SyntheticRun) -> None:
            run.events.append(event(3, "diagnostic", {}))

        def duplicate_check(run: SyntheticRun) -> None:
            duplicate = copy.deepcopy(run.events[0])
            duplicate["seq"] = 2
            run.events[1]["seq"] = 3
            run.events.insert(1, duplicate)

        def missing_check(run: SyntheticRun) -> None:
            run.plan["required_checks"] = ["V1.ABSENT"]

        def empty_checklist(run: SyntheticRun) -> None:
            run.plan["required_checks"] = []

        def event_not_indexed(run: SyntheticRun) -> None:
            run.plan["event_streams"] = ["synthetic/other.jsonl"]

        def missing_index(run: SyntheticRun) -> None:
            run.plan["evidence_index"] = "missing-index.json"

        def missing_evidence_file(run: SyntheticRun) -> None:
            run.index_mutator = lambda index: index["entries"][0].update(
                path="synthetic/absent.jsonl"
            )

        def duplicate_index_path(run: SyntheticRun) -> None:
            run.index_mutator = lambda index: index["entries"].append(
                copy.deepcopy(index["entries"][0])
            )

        def consumer_mismatch(run: SyntheticRun) -> None:
            run.index_mutator = lambda index: index["entries"][0].update(
                consuming_checks=["V1.OTHER"]
            )

        def check_evidence_not_indexed(run: SyntheticRun) -> None:
            run.events[0]["payload"]["evidence"] = ["synthetic/not-indexed.json"]

        def traversal(run: SyntheticRun) -> None:
            run.index_mutator = lambda index: index["entries"][0].update(path="../events.jsonl")

        def absolute_path(run: SyntheticRun) -> None:
            run.index_mutator = lambda index: index["entries"][0].update(path="C:/events.jsonl")

        def hash_mismatch(run: SyntheticRun) -> None:
            run.index_mutator = lambda index: index["entries"][0].update(sha256="0" * 64)

        def size_mismatch(run: SyntheticRun) -> None:
            run.index_mutator = lambda index: index["entries"][0].update(
                bytes=index["entries"][0]["bytes"] + 1
            )

        def crossed_suite_terminals(run: SyntheticRun) -> None:
            extra_check = event(
                3,
                "check_result",
                {
                    "id": "V1.EXTRA",
                    "result": "FAIL",
                    "reason": "seeded crossed terminal",
                    "evidence": [EVENT_PATH],
                    "failure_class": "PANEL_LIFECYCLE",
                },
            )
            extra_check["suite"] = "synthetic-extra"
            extra_terminal = event(4, "suite_terminal", {"result": "PASS"})
            extra_terminal["suite"] = "synthetic-extra"
            run.events[1]["payload"]["result"] = "FAIL"
            run.events.extend([extra_check, extra_terminal])
            run.index_mutator = lambda index: index["entries"][0].update(
                consuming_checks=[CHECK_ID, "V1.EXTRA"]
            )

        controls = [
            ("malformed-json", malformed_json, "PROVENANCE"),
            ("duplicate-json-key", duplicate_json_key, "PROVENANCE"),
            ("missing-field", missing_field, "PROVENANCE"),
            ("wrong-schema", wrong_schema, "PROVENANCE"),
            ("duplicate-seq", duplicate_seq, "PROVENANCE"),
            ("out-of-order-seq", out_of_order, "PROVENANCE"),
            ("absent-terminal", missing_terminal, "TIMEOUT_OR_CRASH"),
            ("event-after-terminal", after_terminal, "PROVENANCE"),
            ("duplicate-check", duplicate_check, "PROVENANCE"),
            ("missing-required-check", missing_check, "PROVENANCE"),
            ("empty-checklist", empty_checklist, "PROVENANCE"),
            ("event-stream-not-indexed", event_not_indexed, "PROVENANCE"),
            ("missing-evidence-index", missing_index, "PROVENANCE"),
            ("missing-evidence-file", missing_evidence_file, "PROVENANCE"),
            ("duplicate-index-path", duplicate_index_path, "PROVENANCE"),
            ("evidence-consumer-mismatch", consumer_mismatch, "PROVENANCE"),
            ("check-evidence-not-indexed", check_evidence_not_indexed, "PROVENANCE"),
            ("traversal-evidence-path", traversal, "PROVENANCE"),
            ("absolute-evidence-path", absolute_path, "PROVENANCE"),
            ("evidence-hash-mismatch", hash_mismatch, "PROVENANCE"),
            ("evidence-size-mismatch", size_mismatch, "PROVENANCE"),
            ("crossed-suite-terminals", crossed_suite_terminals, "PROVENANCE"),
        ]
        for name, mutate, expected in controls:
            with self.subTest(name=name):
                self.run_fault(name, mutate, expected)

    def test_every_stable_failure_class_round_trips(self) -> None:
        for failure_class in m31_reduce.FAILURE_CLASSES:
            with self.subTest(failure_class=failure_class):
                run = SyntheticRun()
                self.addCleanup(run.close)
                run.events[0]["payload"].update(
                    result="FAIL",
                    reason=f"seeded {failure_class}",
                    failure_class=failure_class,
                )
                run.events[1]["payload"]["result"] = "FAIL"
                verdict = run.reduce()
                print(f"NEGCTL fault=seed-{failure_class} observed={verdict['failure_class']}")
                self.assertEqual("FAIL", verdict["result"])
                self.assertEqual(failure_class, verdict["failure_class"])

    def test_unknown_failure_class_is_provenance(self) -> None:
        def mutate(run: SyntheticRun) -> None:
            run.events[0]["payload"].update(
                result="FAIL",
                reason="unknown class",
                failure_class="NOT_A_STABLE_CLASS",
            )
            run.events[1]["payload"]["result"] = "FAIL"

        self.run_fault("unknown-failure-class", mutate, "PROVENANCE")

    def test_exit_code_contract(self) -> None:
        self.assertEqual(0, m31_reduce.verdict_exit_code({"result": "PASS"}))
        self.assertEqual(
            10,
            m31_reduce.verdict_exit_code({"result": "FAIL", "failure_class": "PANEL_LIFECYCLE"}),
        )
        self.assertEqual(
            11,
            m31_reduce.verdict_exit_code({"result": "FAIL", "failure_class": "PROVENANCE"}),
        )
        self.assertEqual(
            12,
            m31_reduce.verdict_exit_code({"result": "FAIL", "failure_class": "TIMEOUT_OR_CRASH"}),
        )

    def test_verdict_schema_taxonomy_matches_reducer(self) -> None:
        schema = json.loads(
            (REPO / "schemas" / "m31" / "m31-verdict-v1.schema.json").read_text(
                encoding="utf-8"
            )
        )
        enum = schema["properties"]["failure_class"]["oneOf"][1]["enum"]
        self.assertEqual(list(m31_reduce.FAILURE_CLASSES), enum)


if __name__ == "__main__":
    unittest.main(verbosity=2)
