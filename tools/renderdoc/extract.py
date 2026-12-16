#
# _rdpy_extract.py  -- headless RenderDoc 1.44 extraction harness
#
# Run via:  qrenderdoc.exe --python _rdpy_extract.py -- <capture.rdc> <out_prefix> [eventId]
# (the qrenderdoc --python runs this BEFORE the UI opens; we write output then ask the app to quit)
#
# Goal: for a chosen world-textured draw, dump:
#   - the read-only descriptor bound at Vulkan set 1, binding 1 (the albedo image)
#   - save its CONTENT as <out_prefix>.png
#   - the vertex UV input attribute (format/offset/vb)
#   - the fragment-stage constant block(s) (material UBO) bytes
#   - a full per-draw text report
#
# Works both inside qrenderdoc (pyrenderdoc global) and standalone (if renderdoc importable).

import sys
import os
import struct

# ---- unconditional boot trace (proves the script body runs + which branch) ----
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
def _boot(msg):
    try:
        with open(_bg_boot_path("_rdpy_boot.txt"), "a", buffering=1) as _bf:
            _bf.write(str(msg) + "\n")
            _bf.flush()
            os.fsync(_bf.fileno())
    except Exception:
        pass

_ARGV = list(getattr(sys, 'argv', []))  # qrenderdoc embedded interpreter has NO sys.argv -> guard it
_boot("BOOT: script body entered; argv=%r" % (_ARGV,))
_boot("BOOT: pyrenderdoc in globals = %s ; renderdoc in modules = %s ; _renderdoc in modules = %s" % (
    'pyrenderdoc' in globals(), 'renderdoc' in sys.modules, '_renderdoc' in sys.modules))

# ---- import renderdoc ----
if 'renderdoc' not in sys.modules and '_renderdoc' not in sys.modules:
    import renderdoc
rd = sys.modules['renderdoc']

# ---------- argument parsing ----------
# IMPORTANT: qrenderdoc's embedded interpreter has NO sys.argv. We pass args via env vars.
CAP = os.environ.get('RDPY_CAP')
OUT = os.environ.get('RDPY_OUT')
WANT_EVENT = None
if os.environ.get('RDPY_EVENT'):
    try:
        WANT_EVENT = int(os.environ['RDPY_EVENT'])
    except Exception:
        WANT_EVENT = None

_boot("BOOT: CAP=%r OUT=%r WANT_EVENT=%r" % (CAP, OUT, WANT_EVENT))
if not CAP or not OUT:
    _boot("BOOT: missing CAP/OUT env vars")

REPORT = OUT + "_report.txt"
LISTING = OUT + "_actions.txt"

def log(msg):
    _boot("LOG: " + str(msg))
    try:
        sys.stderr.write("RDPY: " + str(msg) + "\n")
        sys.stderr.flush()
    except Exception:
        pass

_report_lines = []
def rep(msg=""):
    _report_lines.append(str(msg))
    log(msg)

def flush_report():
    try:
        with open(REPORT, 'w', encoding='utf-8', errors='replace') as f:
            f.write("\n".join(_report_lines) + "\n")
    except Exception as e:
        log("flush_report failed: %r" % e)

# ---------- helpers ----------
def fmt_resfmt(rfmt):
    try:
        return str(rfmt.Name())
    except Exception:
        try:
            return "%s x%d" % (str(rfmt.compType), rfmt.compCount)
        except Exception:
            return repr(rfmt)

def tex_by_id(controller, rid):
    for t in controller.GetTextures():
        if t.resourceId == rid:
            return t
    return None

def res_name(controller, rid):
    try:
        for r in controller.GetResources():
            if r.resourceId == rid:
                return r.name
    except Exception:
        pass
    return ""

def is_null(rid):
    try:
        return rid == rd.ResourceId.Null()
    except Exception:
        return False

# Recursively flatten the action tree
def flatten(actions, out):
    for a in actions:
        out.append(a)
        if a.children:
            flatten(a.children, out)

def action_name(controller, a):
    try:
        return a.GetName(controller.GetStructuredFile())
    except Exception:
        return "<noname>"

# ---------- main worker ----------
def sampleCode(controller):
    rep("=== RDPY extraction ===")
    rep("capture: %s" % CAP)
    rep("out prefix: %s" % OUT)

    api = controller.GetAPIProperties()
    rep("API: %s  (pipelineType=%s)" % (str(api.pipelineType), str(api.localRenderer)))

    roots = controller.GetRootActions()
    allactions = []
    flatten(roots, allactions)
    rep("total actions (flattened): %d" % len(allactions))

    # Build a listing file of all draw actions with classification info.
    drawflags = rd.ActionFlags.Drawcall
    draws = [a for a in allactions if (a.flags & drawflags)]
    rep("draw actions: %d" % len(draws))

    listing = []
    listing.append("eventId\tnumIndices\tnumInstances\tname")
    for a in draws:
        nm = action_name(controller, a)
        ni = getattr(a, 'numIndices', -1)
        nin = getattr(a, 'numInstances', -1)
        listing.append("%d\t%d\t%d\t%s" % (a.eventId, ni, nin, nm))
    try:
        with open(LISTING, 'w', encoding='utf-8', errors='replace') as f:
            f.write("\n".join(listing) + "\n")
        rep("wrote action listing: %s" % LISTING)
    except Exception as e:
        rep("listing write failed: %r" % e)

    # Pick the target draw.
    target = None
    if WANT_EVENT is not None:
        for a in draws:
            if a.eventId == WANT_EVENT:
                target = a
                break
        if target is None:
            rep("WARN: requested eventId %d not found among draws; will auto-pick" % WANT_EVENT)
    if target is None and draws:
        # auto-pick: biggest world draw (most indices). The caller can refine later via the listing.
        target = max(draws, key=lambda a: getattr(a, 'numIndices', 0))
        rep("auto-picked biggest draw eventId=%d numIndices=%d" % (target.eventId, target.numIndices))

    if target is None:
        rep("NO draw actions found. Aborting extraction.")
        flush_report()
        return

    rep("")
    rep(">>> TARGET DRAW eventId=%d  name=%s  numIndices=%d  numInstances=%d" %
        (target.eventId, action_name(controller, target),
         getattr(target, 'numIndices', -1), getattr(target, 'numInstances', -1)))

    # Move to that event.
    controller.SetFrameEvent(target.eventId, True)

    pipe = controller.GetPipelineState()

    # ----- shaders bound -----
    for stage_name, stage in [("Vertex", rd.ShaderStage.Vertex),
                              ("Fragment", rd.ShaderStage.Fragment)]:
        try:
            shid = pipe.GetShader(stage)
            rep("%s shader: %s (%s)" % (stage_name, str(int(shid)) if not is_null(shid) else "NULL",
                                        res_name(controller, shid)))
        except Exception as e:
            rep("%s shader query failed: %r" % (stage_name, e))

    # ----- vertex inputs (find UV) -----
    rep("")
    rep("--- Vertex input attributes ---")
    try:
        vins = pipe.GetVertexInputs()
        vbs = pipe.GetVBuffers()
        for i, vi in enumerate(vins):
            rep("attr[%d] name=%s fmt=%s vb=%d byteOffset=%d used=%s perInstance=%s" %
                (i, vi.name, fmt_resfmt(vi.format), vi.vertexBuffer, vi.byteOffset,
                 vi.used, vi.perInstance))
        rep("vertex buffers bound: %d" % len(vbs))
        for i, vb in enumerate(vbs):
            rep("  vb[%d] res=%s offset=%d stride=%d size=%d" %
                (i, str(int(vb.resourceId)) if not is_null(vb.resourceId) else "NULL",
                 vb.byteOffset, vb.byteStride, vb.byteSize))
    except Exception as e:
        rep("vertex input query failed: %r" % e)

    # ----- fragment constant blocks (material UBO) -----
    rep("")
    rep("--- Fragment constant blocks (material UBO candidates) ---")
    try:
        refl = pipe.GetShaderReflection(rd.ShaderStage.Fragment)
        cbs = pipe.GetConstantBlocks(rd.ShaderStage.Fragment, False)
        rep("fragment constant blocks: %d" % len(cbs))
        for ud in cbs:
            acc = ud.access
            d = ud.descriptor
            cbidx = acc.index
            cbname = ""
            setn = -1
            bindn = -1
            if refl is not None and 0 <= cbidx < len(refl.constantBlocks):
                cb = refl.constantBlocks[cbidx]
                cbname = cb.name
                setn = cb.fixedBindSetOrSpace
                bindn = cb.fixedBindNumber
            rep("  CB idx=%d name=%s set=%d binding=%d  buf=%s offset=%d size=%d" %
                (cbidx, cbname, setn, bindn,
                 str(int(d.resource)) if not is_null(d.resource) else "NULL",
                 d.byteOffset, d.byteSize))
            # dump raw bytes of the UBO
            if not is_null(d.resource) and d.byteSize > 0 and d.byteSize <= 4096:
                try:
                    raw = controller.GetBufferData(d.resource, d.byteOffset, d.byteSize)
                    rep("    raw bytes (%d): %s" % (len(raw), raw.hex()))
                    # interpret as floats
                    n = len(raw) // 4
                    floats = struct.unpack('<%df' % n, raw[:n*4])
                    rep("    as f32[%d]: %s" % (n, ", ".join("%.4f" % x for x in floats)))
                except Exception as e:
                    rep("    UBO read failed: %r" % e)
    except Exception as e:
        rep("constant block query failed: %r" % e)

    # ----- read-only resources (find set 1 binding 1 albedo) -----
    rep("")
    rep("--- Fragment read-only resources (textures) ---")
    target_descriptor = None
    target_texid = None
    try:
        refl = pipe.GetShaderReflection(rd.ShaderStage.Fragment)
        ros = pipe.GetReadOnlyResources(rd.ShaderStage.Fragment, False)
        rep("fragment read-only resources: %d" % len(ros))
        for ud in ros:
            acc = ud.access
            d = ud.descriptor
            idx = acc.index
            rname = ""
            setn = -1
            bindn = -1
            if refl is not None and 0 <= idx < len(refl.readOnlyResources):
                sr = refl.readOnlyResources[idx]
                rname = sr.name
                setn = sr.fixedBindSetOrSpace
                bindn = sr.fixedBindNumber
            texid = d.resource
            t = tex_by_id(controller, texid) if not is_null(texid) else None
            dims = ("%dx%d" % (t.width, t.height)) if t else "?"
            mips = (t.mips if t else -1)
            tfmt = (fmt_resfmt(t.format) if t else "?")
            rep("  RO idx=%d name=%s set=%d binding=%d  tex=%s [%s] mips=%s fmt=%s firstMip=%d numMips=%d" %
                (idx, rname, setn, bindn,
                 str(int(texid)) if not is_null(texid) else "NULL",
                 dims, str(mips), tfmt, d.firstMip, d.numMips))
            # Match set 1 binding 1
            if setn == 1 and bindn == 1 and not is_null(texid):
                target_descriptor = d
                target_texid = texid
                rep("    *** MATCH set 1 binding 1 -> albedo tex %d ***" % int(texid))
    except Exception as e:
        rep("read-only resource query failed: %r" % e)

    # Fallback: if no exact set1/binding1, take the first/biggest read-only image.
    if target_texid is None:
        rep("")
        rep("No exact set1/binding1 match; falling back to the largest bound read-only texture.")
        try:
            ros = pipe.GetReadOnlyResources(rd.ShaderStage.Fragment, True)
            best = None
            bestpix = -1
            for ud in ros:
                d = ud.descriptor
                texid = d.resource
                if is_null(texid):
                    continue
                t = tex_by_id(controller, texid)
                if t is None:
                    continue
                pix = t.width * t.height
                if pix > bestpix:
                    bestpix = pix
                    best = (d, texid, t)
            if best:
                target_descriptor, target_texid, _t = best
                rep("fallback chose tex %d (%dx%d)" % (int(target_texid), _t.width, _t.height))
        except Exception as e:
            rep("fallback failed: %r" % e)

    # ----- save the albedo texture content -----
    rep("")
    if target_texid is not None and not is_null(target_texid):
        t = tex_by_id(controller, target_texid)
        rep("SAVING albedo texture resourceId=%d  %dx%d  mips=%d  fmt=%s  name=%s" %
            (int(target_texid), t.width if t else -1, t.height if t else -1,
             t.mips if t else -1, fmt_resfmt(t.format) if t else "?",
             res_name(controller, target_texid)))
        texsave = rd.TextureSave()
        texsave.resourceId = target_texid
        texsave.alpha = rd.AlphaMapping.Preserve
        texsave.mip = 0
        texsave.slice.sliceIndex = 0
        texsave.destType = rd.FileType.PNG
        png = OUT + ".png"
        try:
            result = controller.SaveTexture(texsave, png)
            rep("SaveTexture -> %s  result=%s" % (png, str(result)))
            if os.path.exists(png):
                rep("PNG written, size=%d bytes" % os.path.getsize(png))
            else:
                rep("WARN: PNG not present after SaveTexture")
        except Exception as e:
            rep("SaveTexture failed: %r" % e)
    else:
        rep("No albedo texture found to save.")

    rep("")
    rep("=== DONE ===")
    flush_report()

# ---------- entry ----------
def loadCapture(filename):
    _boot("loadCapture: OpenCaptureFile")
    cap = rd.OpenCaptureFile()
    _boot("loadCapture: OpenFile %s" % filename)
    result = cap.OpenFile(filename, '', None)
    _boot("loadCapture: OpenFile result=%s" % str(result))
    if result != rd.ResultCode.Succeeded:
        raise RuntimeError("Couldn't open file: " + str(result))
    if not cap.LocalReplaySupport():
        raise RuntimeError("Capture cannot be replayed")
    _boot("loadCapture: OpenCapture (replay init, slow)...")
    result, controller = cap.OpenCapture(rd.ReplayOptions(), None)
    _boot("loadCapture: OpenCapture result=%s" % str(result))
    if result != rd.ResultCode.Succeeded:
        raise RuntimeError("Couldn't initialise replay: " + str(result))
    return cap, controller

def run_standalone():
    # When this script runs inside qrenderdoc's embedded interpreter (which is our case via
    # --python), the replay system is already initialised by the host process, so we must NOT
    # call InitialiseReplay again. We detect "embedded" by the absence of sys.argv (a real
    # standalone python invocation would have argv). Initialise only if truly standalone.
    embedded = not hasattr(sys, 'argv') or len(getattr(sys, 'argv', [])) == 0
    _boot("run_standalone: embedded=%s" % embedded)
    did_init = False
    if not embedded:
        try:
            rd.InitialiseReplay(rd.GlobalEnvironment(), [])
            did_init = True
        except Exception as e:
            _boot("InitialiseReplay skipped/failed: %r" % e)
    cap, controller = loadCapture(CAP)
    try:
        sampleCode(controller)
    finally:
        try:
            controller.Shutdown()
        except Exception as e:
            _boot("controller.Shutdown err %r" % e)
        try:
            cap.Shutdown()
        except Exception as e:
            _boot("cap.Shutdown err %r" % e)
        if did_init:
            try:
                rd.ShutdownReplay()
            except Exception as e:
                _boot("ShutdownReplay err %r" % e)
    # request the UI to quit so the process exits
    try:
        from PySide2 import QtWidgets, QtCore
        app = QtWidgets.QApplication.instance()
        if app is not None:
            _boot("scheduling app.quit")
            QtCore.QTimer.singleShot(200, app.quit)
    except Exception as e:
        _boot("quit-sched err %r" % e)

def run_in_ui():
    # Inside qrenderdoc: pyrenderdoc global is the CaptureContext.
    log("running inside qrenderdoc UI; loading capture via CaptureContext")
    # Load the capture into the UI context, then BlockInvoke our worker on the replay controller.
    # We must load synchronously. CaptureContext.LoadCapture(filename, ...) is async; instead we
    # open our own controller against the same file for determinism.
    try:
        cap, controller = loadCapture(CAP)
        try:
            sampleCode(controller)
        finally:
            controller.Shutdown()
            cap.Shutdown()
    except Exception as e:
        rep("run_in_ui own-controller path failed: %r" % e)
        flush_report()
    # Ask the UI to quit so the process exits and the Bash tool returns.
    try:
        pyrenderdoc.Extensions  # touch to ensure object exists
    except Exception:
        pass
    try:
        # qt.app gives the QApplication; quit it.
        from PySide2 import QtWidgets
        app = QtWidgets.QApplication.instance()
        if app is not None:
            log("requesting QApplication.quit()")
            app.quit()
    except Exception as e:
        log("could not request app quit via PySide2: %r" % e)

try:
    if 'pyrenderdoc' in globals():
        _boot("BOOT: taking run_in_ui() branch")
        run_in_ui()
        _boot("BOOT: run_in_ui() returned")
    else:
        _boot("BOOT: taking run_standalone() branch")
        run_standalone()
        _boot("BOOT: run_standalone() returned")
except Exception as e:
    _boot("BOOT: FATAL %r" % e)
    rep("FATAL: %r" % e)
    import traceback
    rep(traceback.format_exc())
    flush_report()
_boot("BOOT: module end reached")
