#
# _rdpy_survey.py -- for EVERY draw, dump the set-1/binding-1 albedo texture (id,name,dims,fmt)
# plus the material UBO offset, so HS vs NR can be correlated draw-by-draw.
# Args via env: RDPY_CAP, RDPY_OUT  (writes <OUT>_survey.tsv)
#
import os, sys, struct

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
def _boot(m):
    try:
        with open(_bg_boot_path("_rdpy_boot.txt"),"a",buffering=1) as f:
            f.write(str(m)+"\n"); f.flush(); os.fsync(f.fileno())
    except Exception: pass

if 'renderdoc' not in sys.modules and '_renderdoc' not in sys.modules:
    import renderdoc
rd = sys.modules['renderdoc']

CAP = os.environ.get('RDPY_CAP')
OUT = os.environ.get('RDPY_OUT')
TSV = OUT + "_survey.tsv"
_boot("SURVEY start CAP=%r OUT=%r" % (CAP, OUT))

def is_null(rid):
    try: return rid == rd.ResourceId.Null()
    except Exception: return False

def flatten(acts, out):
    for a in acts:
        out.append(a)
        if a.children: flatten(a.children, out)

def fmtname(rfmt):
    try: return str(rfmt.Name())
    except Exception: return "?"

def sampleCode(controller):
    texmap = {}
    for t in controller.GetTextures():
        texmap[int(t.resourceId)] = t
    resname = {}
    for r in controller.GetResources():
        resname[int(r.resourceId)] = r.name

    roots = controller.GetRootActions()
    alla = []
    flatten(roots, alla)
    draws = [a for a in alla if (a.flags & rd.ActionFlags.Drawcall)]
    _boot("SURVEY draws=%d" % len(draws))

    rows = ["eventId\tnumIndices\talbedoTexId\talbedoName\tdims\tmips\tfmt\tmatUBOoffset\tmatUBObuf\tdrawName"]
    for a in draws:
        try:
            controller.SetFrameEvent(a.eventId, False)
            pipe = controller.GetPipelineState()
            refl = pipe.GetShaderReflection(rd.ShaderStage.Fragment)
            albId = -1; albName=""; dims="?"; mips=-1; fmt="?"
            ros = pipe.GetReadOnlyResources(rd.ShaderStage.Fragment, False)
            for ud in ros:
                acc = ud.access; d = ud.descriptor; idx = acc.index
                setn=-1; bindn=-1
                if refl is not None and 0 <= idx < len(refl.readOnlyResources):
                    sr = refl.readOnlyResources[idx]
                    setn = sr.fixedBindSetOrSpace; bindn = sr.fixedBindNumber
                if setn==1 and bindn==1 and not is_null(d.resource):
                    albId = int(d.resource)
                    t = texmap.get(albId)
                    if t:
                        dims = "%dx%d" % (t.width, t.height); mips=t.mips; fmt=fmtname(t.format)
                    albName = resname.get(albId, "")
                    break
            # material UBO offset
            uoff=-1; ubuf=-1
            cbs = pipe.GetConstantBlocks(rd.ShaderStage.Fragment, False)
            for ud in cbs:
                d = ud.descriptor; acc = ud.access
                cbidx = acc.index
                nm=""
                if refl is not None and 0 <= cbidx < len(refl.constantBlocks):
                    nm = refl.constantBlocks[cbidx].name
                if nm == "material" and not is_null(d.resource):
                    uoff = d.byteOffset; ubuf = int(d.resource); break
            dn = a.GetName(controller.GetStructuredFile())
            rows.append("%d\t%d\t%d\t%s\t%s\t%d\t%s\t%d\t%d\t%s" % (
                a.eventId, getattr(a,'numIndices',-1), albId, albName, dims, mips, fmt, uoff, ubuf, dn))
        except Exception as e:
            rows.append("%d\tERR\t-1\t%r" % (a.eventId, e))
    with open(TSV, "w", encoding="utf-8", errors="replace") as f:
        f.write("\n".join(rows)+"\n")
    _boot("SURVEY wrote %s (%d rows)" % (TSV, len(rows)-1))

try:
    cap = rd.OpenCaptureFile()
    res = cap.OpenFile(CAP, '', None)
    if res != rd.ResultCode.Succeeded:
        _boot("OpenFile fail %s" % res); raise SystemExit
    res, controller = cap.OpenCapture(rd.ReplayOptions(), None)
    if res != rd.ResultCode.Succeeded:
        _boot("OpenCapture fail %s" % res); raise SystemExit
    try:
        sampleCode(controller)
    finally:
        controller.Shutdown(); cap.Shutdown()
except Exception as e:
    _boot("SURVEY FATAL %r" % e)
try:
    from PySide2 import QtWidgets, QtCore
    app = QtWidgets.QApplication.instance()
    if app is not None:
        QtCore.QTimer.singleShot(200, app.quit)
except Exception: pass
_boot("SURVEY done")
