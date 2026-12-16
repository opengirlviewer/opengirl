import os, sys, time
# Boot-log folder (2026-12-13): BG_SCRATCH_DIR from the environment, else from the
# suite's ONE config file (tools/suite_config.local.env), else the system temp folder.
# qrenderdoc's embedded interpreter may lack __file__, so every step is guarded.
def _bg_boot_path(name):
    d = os.environ.get("BG_SCRATCH_DIR")
    if not d:
        try:
            import importlib.util
            _p = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "suite_config.py")
            _s = importlib.util.spec_from_file_location("suite_config", _p)
            _m = importlib.util.module_from_spec(_s); _s.loader.exec_module(_m)
            d = _m.get("BG_SCRATCH_DIR")
        except Exception:
            d = None
    if not d:
        import tempfile
        d = tempfile.gettempdir()
    return os.path.join(d, name)
def w(msg):
    with open(_bg_boot_path("_rdpy_boot.txt"), "a", buffering=1) as fh:
        fh.write("[%.3f] %s\n" % (time.time(), msg)); fh.flush(); os.fsync(fh.fileno())
w("P1 entered argv=%r" % (sys.argv,))
w("P2 renderdoc in modules=%s pyrenderdoc in globals=%s" % ('renderdoc' in sys.modules, 'pyrenderdoc' in globals()))
w("P3 about to import renderdoc")
try:
    import renderdoc as rd
    w("P4 renderdoc imported")
except Exception as e:
    w("P4 import failed %r" % e)
w("P5 done; sleeping-free exit")
