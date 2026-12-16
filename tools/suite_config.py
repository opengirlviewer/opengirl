"""tools/suite_config.py -- loader for the test-tool suite's ONE config file.

    import suite_config as cfg          # with tools/ on sys.path
    repo = cfg.get("BG_REPO_ROOT")

Lookup order for every key, highest first:
  1. an environment variable of the same name (non-empty)
  2. the config file: $BG_SUITE_CONFIG if set, else tools/suite_config.local.env
  3. the built-in default below (script-relative; never a fixed machine path)

Copy tools/suite_config.template.env to tools/suite_config.local.env to start.
The .local.env file is git-ignored. Same file and keys as tools/suite_config.ps1.
See tools/SUITE.md. Standard library only.
"""
import os
import tempfile

TOOLS_DIR = os.path.dirname(os.path.abspath(__file__))
_cache = None


def config_path():
    return os.environ.get("BG_SUITE_CONFIG") or os.path.join(TOOLS_DIR, "suite_config.local.env")


def _read():
    out = {}
    p = config_path()
    if os.path.isfile(p):
        with open(p, encoding="utf-8", errors="replace") as fh:
            for line in fh:
                t = line.strip()
                if not t or t.startswith("#") or "=" not in t:
                    continue
                k, v = t.split("=", 1)
                k, v = k.strip(), v.strip()
                if k and v:
                    out[k] = v
    return out


def _default(key):
    if key == "BG_REPO_ROOT":
        return os.path.normpath(os.path.join(TOOLS_DIR, ".."))
    if key == "BG_VIEWER_BUILD_DIR":
        return os.path.join(get("BG_REPO_ROOT"), "dist-newstyle", "build", "x86_64-windows", "ghc-9.12.2",
                            "opengirlH-0.2.0.0", "x", "opengirl", "build", "opengirl")
    if key == "BG_REPLAY_CAPTURE":
        return os.path.join(get("BG_REPO_ROOT"), "captures", "TestVenue_busy_20260614.nrpcap")
    if key in ("BG_PERF_DIR", "BG_OUT_DIR"):
        return get("BG_REPO_ROOT")
    if key == "BG_PERF_GLOB":
        return os.path.join(get("BG_PERF_DIR"), "perf_*_dd*.csv")
    if key == "BG_SCRATCH_DIR":
        return tempfile.gettempdir()
    return ""


def get(key):
    global _cache
    v = os.environ.get(key)
    if v:
        return v
    if _cache is None:
        _cache = _read()
    if key in _cache:
        return _cache[key]
    return _default(key)


if __name__ == "__main__":
    # print the resolved value of every key (paths only; the file holds no secrets)
    for k in ("BG_REPO_ROOT", "BG_VIEWER_BUILD_DIR", "BG_REPLAY_CAPTURE", "BG_PERF_DIR", "BG_OUT_DIR",
              "BG_ASSET_CACHE_DIR", "BG_PERF_GLOB", "BG_SCRATCH_DIR"):
        print(f"{k}={get(k)}")
    print(f"# config file: {config_path()} ({'found' if os.path.isfile(config_path()) else 'not found, defaults used'})")
