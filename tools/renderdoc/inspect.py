#
# inspect.py -- headless RenderDoc 1.44 workhorse for the cobblestone hunt.
#
# Modes (env-driven; run via: qrenderdoc.exe --python tools\renderdoc\inspect.py):
#   RDPY_CAP   = capture.rdc                (required)
#   RDPY_OUT   = output prefix              (required)
#   RDPY_PX    = "x,y"   (optional)  -> PixelHistory on the SCENE color target at (x,y)
#                                       => prints every draw that wrote that pixel (eventId,
#                                          passed, color) = the definitive draw identity.
#   RDPY_EVENT = eventId (optional)  -> dump that draw fully (albedo PNG, MaterialUBO bytes,
#                                       vertex inputs, output targets).
#
# Always saves: <OUT>_scene.png (main scene color target, final state, no UI overlay) and
#               <OUT>_swap.png  (swapchain image = exactly what's on screen incl. ImGui).
# Coords for RDPY_PX are in the SCENE-color pixel space (== _scene.png pixels).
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
def boot(m):
    try:
        with open(_bg_boot_path("_rdinspect_boot.txt"), "a", buffering=1) as f:
            f.write(str(m) + "\n"); f.flush(); os.fsync(f.fileno())
    except Exception: pass

if 'renderdoc' not in sys.modules and '_renderdoc' not in sys.modules:
    import renderdoc
rd = sys.modules['renderdoc']

CAP = os.environ.get('RDPY_CAP'); OUT = os.environ.get('RDPY_OUT')
PX  = os.environ.get('RDPY_PX')
EV  = os.environ.get('RDPY_EVENT')
TEXDUMP = os.environ.get('RDPY_TEXDUMP')  # "WxH" e.g. "1024x1024" -> save all BC7 textures of that size
USAGE = os.environ.get('RDPY_USAGE')      # resourceId int -> list draws that bind/use this texture
POSTVS = os.environ.get('RDPY_POSTVS')    # "ev,ev,..." -> dump post-VS clip/NDC bbox per draw
OBJID = os.environ.get('RDPY_OBJID')      # "x,y;x,y;..." -> read R32_UINT object-id G-buffer at pixels
boot("INSPECT start CAP=%r OUT=%r PX=%r EV=%r TEXDUMP=%r USAGE=%r POSTVS=%r OBJID=%r" % (CAP, OUT, PX, EV, TEXDUMP, USAGE, POSTVS, OBJID))

def is_null(rid):
    try: return rid == rd.ResourceId.Null()
    except Exception: return False

def fmtname(rfmt):
    try: return str(rfmt.Name())
    except Exception: return "?"

def flatten(acts, out):
    for a in acts:
        out.append(a)
        if a.children: flatten(a.children, out)

_rep = []
def rep(m=""):
    _rep.append(str(m)); boot(m)

def flush(name, lines):
    try:
        with open(name, "w", encoding="utf-8", errors="replace") as f:
            f.write("\n".join(lines) + "\n")
    except Exception as e:
        boot("flush %s err %r" % (name, e))

def save_tex(controller, rid, png, mip=0):
    ts = rd.TextureSave()
    ts.resourceId = rid
    ts.alpha = rd.AlphaMapping.Discard   # opaque output (Preserve => transparent scene-color alpha => blank on Discord)
    ts.mip = mip
    ts.slice.sliceIndex = 0
    ts.destType = rd.FileType.PNG
    try:
        r = controller.SaveTexture(ts, png)
        ok = os.path.exists(png)
        rep("  SaveTexture %s -> %s (exists=%s size=%s)" % (int(rid), png, ok,
            os.path.getsize(png) if ok else -1))
        return ok
    except Exception as e:
        rep("  SaveTexture %s FAILED %r" % (int(rid), e)); return False

def comp_type(t):
    try: return t.format.compType
    except Exception: return rd.CompType.Typeless

def work(controller):
    texmap = {}
    for t in controller.GetTextures():
        texmap[int(t.resourceId)] = t
    resname = {}
    for r in controller.GetResources():
        resname[int(r.resourceId)] = r.name

    roots = controller.GetRootActions()
    alla = []; flatten(roots, alla)
    draws = [a for a in alla if (a.flags & rd.ActionFlags.Drawcall)]
    last_ev = max((a.eventId for a in alla), default=0)
    rep("actions=%d draws=%d last_ev=%d" % (len(alla), len(draws), last_ev))

    # ---- find swapchain image + main scene color target ----
    swap = None
    for t in controller.GetTextures():
        try:
            if t.creationFlags & rd.TextureCategory.SwapBuffer:
                swap = t; break
        except Exception: pass
    # scene color target: from the biggest opaque draw, the bound output target[0]
    scene_rid = None; scene_dims = None
    big = sorted(draws, key=lambda a: getattr(a, 'numIndices', 0), reverse=True)
    for a in big[:40]:
        try:
            controller.SetFrameEvent(a.eventId, False)
            pipe = controller.GetPipelineState()
            outs = pipe.GetOutputTargets()
            for o in outs:
                orid = getattr(o, 'resource', None)
                if orid is None: orid = getattr(o, 'resourceId', None)
                if orid is not None and not is_null(orid):
                    t = texmap.get(int(orid))
                    # skip the swapchain itself; want an offscreen HDR/scene color
                    if t and (swap is None or int(orid) != int(swap.resourceId)):
                        scene_rid = orid
                        scene_dims = (t.width, t.height)
                        break
            if scene_rid is not None: break
        except Exception as e:
            boot("scene-find err %r" % e)
    rep("swap=%s scene_rid=%s dims=%s" % (
        (int(swap.resourceId), swap.width, swap.height) if swap else None,
        int(scene_rid) if scene_rid is not None else None, scene_dims))

    # ---- save backbuffers at final state ----
    controller.SetFrameEvent(last_ev, True)
    if swap is not None:
        save_tex(controller, swap.resourceId, OUT + "_swap.png")
    if scene_rid is not None:
        save_tex(controller, scene_rid, OUT + "_scene.png")

    # ---- PixelHistory (RDPY_PX = "x,y;x,y;..." -> one history per point) ----
    if PX and scene_rid is not None:
      ev_name = {}
      for a in draws: ev_name[a.eventId] = (
          a.GetName(controller.GetStructuredFile()), getattr(a,'numIndices',-1))
      for pt in PX.split(";"):
        pt = pt.strip()
        if not pt: continue
        try:
            x, y = [int(v) for v in pt.split(",")]
            t = texmap.get(int(scene_rid))
            sub = rd.Subresource(0, 0, 0)
            ct = comp_type(t)
            rep("")
            rep("=== PixelHistory scene_rid=%d (%dx%d) at (%d,%d) ct=%s ===" % (
                int(scene_rid), t.width, t.height, x, y, str(ct)))
            hist = controller.PixelHistory(scene_rid, x, y, sub, ct)
            rep("modifications: %d" % len(hist))
            for m in hist:
                try: passed = m.Passed()
                except Exception: passed = "?"
                try:
                    so = m.shaderOut.col
                    scol = "(%.3f,%.3f,%.3f,%.3f)" % (so.floatValue[0], so.floatValue[1],
                                                      so.floatValue[2], so.floatValue[3])
                except Exception: scol = "?"
                try:
                    po = m.postMod.col
                    pcol = "(%.3f,%.3f,%.3f,%.3f)" % (po.floatValue[0], po.floatValue[1],
                                                      po.floatValue[2], po.floatValue[3])
                except Exception: pcol = "?"
                nm, ni = ev_name.get(m.eventId, ("<non-draw>", -1))
                rep("  ev=%d passed=%s ni=%d shaderOut=%s postMod=%s  %s" % (
                    m.eventId, passed, ni, scol, pcol, nm))
        except Exception as e:
            rep("PixelHistory err %r" % e)

    # ---- dump target draw(s) — comma-separated eventIds ----
    if EV:
      for _evstr in str(EV).split(','):
        try:
            tev = int(_evstr)
            rep(""); rep("=== DRAW DUMP eventId=%d ===" % tev)
            controller.SetFrameEvent(tev, True)
            pipe = controller.GetPipelineState()
            # output targets
            for o in pipe.GetOutputTargets():
                orid = getattr(o, 'resource', None)
                if orid is None: orid = getattr(o, 'resourceId', None)
                if orid is not None and not is_null(orid):
                    t = texmap.get(int(orid))
                    rep("  OUT tgt=%d %s" % (int(orid),
                        ("%dx%d %s" % (t.width, t.height, fmtname(t.format))) if t else "?"))
            # vertex inputs + object-space positions of the first verts
            try:
                vbs = pipe.GetVBuffers()
                for i, vi in enumerate(pipe.GetVertexInputs()):
                    rep("  vattr[%d] name=%s fmt=%s vb=%d off=%d used=%s" % (
                        i, vi.name, fmtname(vi.format), vi.vertexBuffer, vi.byteOffset, vi.used))
                for i, vb in enumerate(vbs):
                    rep("  vbuf[%d] res=%s off=%d stride=%d size=%d" % (
                        i, int(vb.resourceId) if not is_null(vb.resourceId) else -1,
                        vb.byteOffset, vb.byteStride, vb.byteSize))
                # object-space positions: vb0, first 8 verts, first 12 bytes = 3 floats
                if vbs and not is_null(vbs[0].resourceId) and vbs[0].byteStride > 0:
                    vb = vbs[0]; st = vb.byteStride
                    raw = controller.GetBufferData(vb.resourceId, vb.byteOffset, 8*st)
                    rep("  -- object-space positions (vb0, first 8 verts) --")
                    for vi in range(min(8, len(raw)//st)):
                        x,y,z = struct.unpack_from('<3f', raw, vi*st)
                        rep("    v%d = (%.3f, %.3f, %.3f)" % (vi, x, y, z))
                # index-side evidence (2026-07-02 foreign-vertex hunt): dump the draw's
                # actual index values + the vertices THEY reference, so out-of-range
                # indices (pairing/stale-offset) split from in-range corrupt data.
                try:
                    act = None
                    for a in alla:
                        if a.eventId == tev: act = a; break
                    ib = pipe.GetIBuffer()
                    idxsz = getattr(ib, 'byteStride', 0) or 2
                    rep("  ibuf res=%s off=%d stride=%d" % (
                        int(ib.resourceId) if not is_null(ib.resourceId) else -1,
                        ib.byteOffset, idxsz))
                    if act is not None:
                        rep("  action ni=%d indexOffset=%d baseVertex=%d inst=%d" % (
                            act.numIndices, act.indexOffset, act.baseVertex, act.numInstances))
                        fmtc = '<H' if idxsz == 2 else '<I'
                        iraw = controller.GetBufferData(ib.resourceId,
                            ib.byteOffset + act.indexOffset*idxsz, 24*idxsz)
                        idxs = [struct.unpack_from(fmtc, iraw, k*idxsz)[0]
                                for k in range(min(24, len(iraw)//idxsz))]
                        rep("  -- first 24 indices -- %s" % idxs)
                        if vbs and not is_null(vbs[0].resourceId) and vbs[0].byteStride > 0:
                            vb = vbs[0]; st = vb.byteStride
                            rep("  -- positions AT those indices (base+idx) --")
                            for ii in idxs[:8]:
                                vi = ii + act.baseVertex
                                raw2 = controller.GetBufferData(vb.resourceId,
                                    vb.byteOffset + vi*st, 12)
                                if len(raw2) >= 12:
                                    x,y,z = struct.unpack_from('<3f', raw2, 0)
                                    rep("    idx=%d -> v%d = (%.3f, %.3f, %.3f)" % (ii, vi, x, y, z))
                except Exception as e: rep("  ib err %r" % e)
            except Exception as e: rep("  vin err %r" % e)
            # vertex-stage constant blocks (model/transform matrix lives here)
            try:
                vrefl = pipe.GetShaderReflection(rd.ShaderStage.Vertex)
                for ud in pipe.GetConstantBlocks(rd.ShaderStage.Vertex, False):
                    d = ud.descriptor; ci = ud.access.index; nm = ""
                    if vrefl and 0 <= ci < len(vrefl.constantBlocks): nm = vrefl.constantBlocks[ci].name
                    if not is_null(d.resource) and 0 < d.byteSize <= 8192:
                        raw = controller.GetBufferData(d.resource, d.byteOffset, d.byteSize)
                        n = len(raw)//4
                        fl = struct.unpack('<%df' % n, raw[:n*4])
                        rep("  VS-CB %s off=%d size=%d f32=%s" % (nm, d.byteOffset, d.byteSize,
                            ", ".join("%.3f" % v for v in fl[:48])))
            except Exception as e: rep("  vs-cb err %r" % e)
            # material UBO bytes
            try:
                refl = pipe.GetShaderReflection(rd.ShaderStage.Fragment)
                for ud in pipe.GetConstantBlocks(rd.ShaderStage.Fragment, False):
                    d = ud.descriptor; ci = ud.access.index; nm = ""
                    if refl and 0 <= ci < len(refl.constantBlocks): nm = refl.constantBlocks[ci].name
                    if not is_null(d.resource) and 0 < d.byteSize <= 4096:
                        raw = controller.GetBufferData(d.resource, d.byteOffset, d.byteSize)
                        n = len(raw)//4
                        fl = struct.unpack('<%df' % n, raw[:n*4])
                        rep("  CB %s off=%d size=%d f32=%s" % (nm, d.byteOffset, d.byteSize,
                            ", ".join("%.4f" % v for v in fl)))
            except Exception as e: rep("  cb err %r" % e)
            # albedo (set1/binding1) -> save PNG
            try:
                refl = pipe.GetShaderReflection(rd.ShaderStage.Fragment)
                for ud in pipe.GetReadOnlyResources(rd.ShaderStage.Fragment, False):
                    d = ud.descriptor; idx = ud.access.index; setn=-1; bindn=-1; nm=""
                    if refl and 0 <= idx < len(refl.readOnlyResources):
                        sr = refl.readOnlyResources[idx]
                        setn = sr.fixedBindSetOrSpace; bindn = sr.fixedBindNumber; nm = sr.name
                    if is_null(d.resource): continue
                    t = texmap.get(int(d.resource))
                    tag = ""
                    if setn==1 and bindn==1:
                        tag = " <ALBEDO set1/bind1>"
                        save_tex(controller, d.resource, OUT + "_ev%d_albedo.png" % tev)
                    rep("  RO set=%d bind=%d tex=%d %s%s" % (setn, bindn, int(d.resource),
                        ("%dx%d %s" % (t.width, t.height, fmtname(t.format))) if t else "?", tag))
            except Exception as e: rep("  ro err %r" % e)
        except Exception as e:
            rep("DRAW DUMP err %r" % e)

    # ---- texture residency dump: save all BC7 textures of a given size ----
    if TEXDUMP:
        try:
            wantw, wanth = [int(v) for v in TEXDUMP.lower().split("x")]
            controller.SetFrameEvent(last_ev, True)
            matches = []
            for t in controller.GetTextures():
                fmt = fmtname(t.format)
                if t.width == wantw and t.height == wanth and "BC7" in fmt:
                    matches.append(t)
            rep(""); rep("=== TEXDUMP %dx%d BC7: %d matches ===" % (wantw, wanth, len(matches)))
            for i, t in enumerate(matches):
                rid = int(t.resourceId)
                png = OUT + "_tex_%d.png" % rid
                ok = save_tex(controller, t.resourceId, png)
                rep("  [%d] tex=%d mips=%d %s -> %s" % (i, rid, t.mips, fmtname(t.format), "ok" if ok else "FAIL"))
        except Exception as e:
            rep("TEXDUMP err %r" % e)

    # ---- post-VS: dump clip/NDC bounding box of the drawn geometry per event ----
    if POSTVS:
        rep(""); rep("=== POST-VS (clip->NDC bbox; w<=0 => behind camera) ===")
        ev_name = {}
        for a in draws: ev_name[a.eventId] = a.GetName(controller.GetStructuredFile())
        for evs in POSTVS.split(","):
            evs = evs.strip()
            if not evs: continue
            try:
                ev = int(evs)
                controller.SetFrameEvent(ev, True)
                pv = controller.GetPostVSData(0, 0, rd.MeshDataStage.VSOut)
                vrid = getattr(pv, 'vertexResourceId', None)
                if vrid is None or is_null(vrid):
                    rep("  ev=%d: no post-VS data (vrid null)  %s" % (ev, ev_name.get(ev,""))); continue
                stride = pv.vertexByteStride; ncount = pv.numIndices
                rd_n = min(ncount, 64)
                raw = controller.GetBufferData(vrid, pv.vertexByteOffset, rd_n*stride)
                # parse first 4 float32 (clip xyzw) per stride
                import struct as _s
                xs=[];ys=[];zs=[];behind=0;pts=[]
                for i in range(rd_n):
                    base=i*stride
                    if base+16>len(raw): break
                    x,y,z,w = _s.unpack_from('<4f', raw, base)
                    if w==0: behind+=1; continue
                    if w<0: behind+=1
                    nx,ny,nz = x/w, y/w, z/w
                    xs.append(nx);ys.append(ny);zs.append(nz)
                    if len(pts)<4: pts.append((round(nx,3),round(ny,3),round(nz,3)))
                if xs:
                    rep("  ev=%d n=%d behind=%d  NDC x[%.3f,%.3f] y[%.3f,%.3f] z[%.3f,%.3f] corners=%s  %s" % (
                        ev, ncount, behind, min(xs),max(xs), min(ys),max(ys), min(zs),max(zs), pts, ev_name.get(ev,"")))
                else:
                    rep("  ev=%d n=%d behind=%d  (all behind camera / no valid pts)  %s" % (ev, ncount, behind, ev_name.get(ev,"")))
            except Exception as e:
                rep("  ev=%s POSTVS err %r" % (evs, e))

    # ---- object-id buffer pixel read: R32_UINT G-buffer value at cobblestone pixels ----
    if OBJID:
        try:
            # find the R32_UINT scene-dim color target (the per-draw object/pick id buffer)
            objtex = None
            tw = swap.width if swap else 1920; th = swap.height if swap else 991
            for t in controller.GetTextures():
                fmt = fmtname(t.format)
                if "R32_UINT" in fmt and t.width == tw and t.height == th:
                    objtex = t; break
            if objtex is None:
                for t in controller.GetTextures():
                    if "R32_UINT" in fmtname(t.format) and t.width >= 256:
                        objtex = t; break
            rep(""); rep("=== OBJID buffer read (R32_UINT object-id) ===")
            if objtex is None:
                rep("  no R32_UINT object-id texture found")
            else:
                rep("  objtex=%d %dx%d %s" % (int(objtex.resourceId), objtex.width, objtex.height, fmtname(objtex.format)))
                controller.SetFrameEvent(last_ev, True)
                sub = rd.Subresource(0, 0, 0)
                for pt in OBJID.split(";"):
                    pt = pt.strip()
                    if not pt: continue
                    x, y = [int(v) for v in pt.split(",")]
                    pv = controller.PickPixel(objtex.resourceId, x, y, sub, rd.CompType.UInt)
                    try: uv = list(pv.uintValue)
                    except Exception: uv = "?"
                    try: iv = list(pv.intValue)
                    except Exception: iv = "?"
                    rep("  (%d,%d) -> uint=%s int=%s" % (x, y, uv, iv))
        except Exception as e:
            rep("OBJID err %r" % e)

    # ---- usage: which draws bind a given resource id ----
    if USAGE:
        try:
            urid = int(USAGE)
            # find the ResourceId object for this int
            target = None
            for t in controller.GetTextures():
                if int(t.resourceId) == urid:
                    target = t.resourceId; break
            rep(""); rep("=== USAGE for resource %d (found=%s) ===" % (urid, target is not None))
            if target is not None:
                ev_name = {}
                for a in draws: ev_name[a.eventId] = (
                    a.GetName(controller.GetStructuredFile()), getattr(a,'numIndices',-1))
                usage = controller.GetUsage(target)
                rep("usage entries: %d" % len(usage))
                seen = set()
                for u in usage:
                    nm, ni = ev_name.get(u.eventId, ("<non-draw>", -1))
                    key = (u.eventId,)
                    if key in seen: continue
                    seen.add(key)
                    try: ut = str(u.usage)
                    except Exception: ut = "?"
                    rep("  ev=%d usage=%s ni=%d %s" % (u.eventId, ut, ni, nm))
        except Exception as e:
            rep("USAGE err %r" % e)

    flush(OUT + "_inspect.txt", _rep)

try:
    cap = rd.OpenCaptureFile()
    if cap.OpenFile(CAP, '', None) != rd.ResultCode.Succeeded:
        boot("OpenFile fail"); raise SystemExit
    res, controller = cap.OpenCapture(rd.ReplayOptions(), None)
    if res != rd.ResultCode.Succeeded:
        boot("OpenCapture fail %s" % res); raise SystemExit
    try: work(controller)
    finally:
        controller.Shutdown(); cap.Shutdown()
except Exception as e:
    boot("FATAL %r" % e)
try:
    from PySide2 import QtWidgets, QtCore
    app = QtWidgets.QApplication.instance()
    if app is not None: QtCore.QTimer.singleShot(200, app.quit)
except Exception: pass
boot("INSPECT done")
