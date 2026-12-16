#
# _rdpy_extract_events.py -- save the set-1/binding-1 albedo PNG for a list of eventIds.
# Env: RDPY_CAP, RDPY_OUT (prefix), RDPY_EVENTS = comma-separated eventIds.
# Writes <OUT>_e<eventId>.png for each, and appends details to <OUT>_events_report.txt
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
CAP=os.environ.get('RDPY_CAP'); OUT=os.environ.get('RDPY_OUT')
EVENTS=[int(x) for x in os.environ.get('RDPY_EVENTS','').split(',') if x.strip()]
REP=OUT+"_events_report.txt"
_boot("EXEV start CAP=%r EVENTS=%r" % (CAP, EVENTS))
def is_null(rid):
    try: return rid==rd.ResourceId.Null()
    except Exception: return False
def fmtname(rf):
    try: return str(rf.Name())
    except Exception: return "?"
lines=[]
def sampleCode(controller):
    texmap={int(t.resourceId):t for t in controller.GetTextures()}
    for ev in EVENTS:
        controller.SetFrameEvent(ev, True)
        pipe=controller.GetPipelineState()
        refl=pipe.GetShaderReflection(rd.ShaderStage.Fragment)
        albId=-1; alb=None
        for ud in pipe.GetReadOnlyResources(rd.ShaderStage.Fragment, False):
            acc=ud.access; d=ud.descriptor; idx=acc.index; setn=-1; bindn=-1
            if refl and 0<=idx<len(refl.readOnlyResources):
                sr=refl.readOnlyResources[idx]; setn=sr.fixedBindSetOrSpace; bindn=sr.fixedBindNumber
            if setn==1 and bindn==1 and not is_null(d.resource):
                albId=int(d.resource); alb=texmap.get(albId); break
        # material UBO
        ub=""
        for ud in pipe.GetConstantBlocks(rd.ShaderStage.Fragment, False):
            d=ud.descriptor; acc=ud.access; nm=""
            if refl and 0<=acc.index<len(refl.constantBlocks): nm=refl.constantBlocks[acc.index].name
            if nm=="material" and not is_null(d.resource):
                raw=controller.GetBufferData(d.resource, d.byteOffset, d.byteSize)
                n=len(raw)//4; fl=struct.unpack('<%df'%n, raw[:n*4])
                ub="off=%d floats=[%s]" % (d.byteOffset, ",".join("%.3f"%x for x in fl))
                break
        dims = ("%dx%d"%(alb.width,alb.height)) if alb else "?"
        fmt = fmtname(alb.format) if alb else "?"
        mips = alb.mips if alb else -1
        lines.append("event %d: albedo tex=%d %s mips=%d fmt=%s | material %s" % (ev, albId, dims, mips, fmt, ub))
        _boot("EXEV ev=%d albedo=%d %s %s" % (ev, albId, dims, fmt))
        if albId>0:
            ts=rd.TextureSave(); ts.resourceId=rd.ResourceId.Null()
            # set resourceId properly
            for t in controller.GetTextures():
                if int(t.resourceId)==albId: ts.resourceId=t.resourceId; break
            ts.alpha=rd.AlphaMapping.Preserve; ts.mip=0; ts.slice.sliceIndex=0; ts.destType=rd.FileType.PNG
            png="%s_e%d.png"%(OUT,ev)
            r=controller.SaveTexture(ts, png)
            lines.append("   saved %s -> %s" % (png, str(r)))
    with open(REP,"w",encoding="utf-8",errors="replace") as f: f.write("\n".join(lines)+"\n")
    _boot("EXEV wrote report")
try:
    cap=rd.OpenCaptureFile(); r=cap.OpenFile(CAP,'',None)
    if r!=rd.ResultCode.Succeeded: _boot("openfile fail"); raise SystemExit
    r,controller=cap.OpenCapture(rd.ReplayOptions(),None)
    if r!=rd.ResultCode.Succeeded: _boot("opencap fail"); raise SystemExit
    try: sampleCode(controller)
    finally: controller.Shutdown(); cap.Shutdown()
except Exception as e:
    _boot("EXEV FATAL %r"%e)
try:
    from PySide2 import QtWidgets, QtCore
    app=QtWidgets.QApplication.instance()
    if app: QtCore.QTimer.singleShot(200, app.quit)
except Exception: pass
_boot("EXEV done")
