"""Shared input handling for the spike_anatomy helper scripts (2026-12-13).

Each argument is either LABEL=GLOB (a named group of perf CSVs, the same form
spike_anatomy.py takes) or a bare GLOB / path (grouped under the label 'ALL').
With no arguments the scripts read BG_PERF_GLOB from the suite's ONE config file
(tools/suite_config.local.env; default <BG_PERF_DIR>/perf_*_dd*.csv).
"""
import glob
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
import suite_config  # noqa: E402  (tools/suite_config.py)


def groups(argv):
    out = {}
    args = list(argv)
    if not args:
        args = [suite_config.get("BG_PERF_GLOB")]
    for a in args:
        label, pat = a.split("=", 1) if ("=" in a and not os.path.exists(a)) else ("ALL", a)
        out.setdefault(label, [])
        out[label] += sorted(glob.glob(pat))
    for label, paths in out.items():
        if not paths:
            print(f"no files for {label}", file=sys.stderr)
    return {k: v for k, v in out.items() if v}


def all_paths(argv):
    seen = []
    for paths in groups(argv).values():
        seen += [p for p in paths if p not in seen]
    return seen
