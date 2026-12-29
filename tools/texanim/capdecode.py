"""capdecode.py - lane D 2026-10-01: decode object state from an .nrpcap capture (our own NetworkCapture format) for
the FSI stream / foliage and club animated-light investigations (Envy); vendored for the TEXANIM census
(tools/texanim/texanim_census.py), which adds the object UUID to each decoded object. Protocol-level only: LLUDP framing, zerocoding,
the ObjectUpdate (High 12) and ObjectUpdateCompressed (High 13) layouts as our own UdpCircuit.hs parses them,
TextureEntry, TextureAnim (16 bytes) and the ExtraParams light block (type 0x20).

  python capdecode.py <cap> anims            texture-animated faces + class vs our consumers
  python capdecode.py <cap> lights           objects whose light / glow / colour changes over time
  python capdecode.py <cap> near X Y Z R     objects within R m of a region-local point (TE per face)
"""
import collections, math, struct, sys

TAG_NAMES = {0x00: 'udp_recv', 0x01: 'udp_send'}


def records(path):
    with open(path, 'rb') as f:
        data = f.read()
    if data[:6] != b'NRPCAP':
        raise SystemExit('capdecode: %s: not an NRPCAP file' % path)
    if len(data) < 32:
        raise SystemExit('capdecode: %s: truncated capture (file header is %d of 32 bytes)' % (path, len(data)))
    off = 32
    while off + 14 <= len(data):
        tag = data[off]
        if tag == 0xFF:   # frame marker: tag, 0, frameNum U32, delta U64 (14 bytes)
            off += 14; continue
        # every other record: tag, seq U32, delta U64, hdrLen U16, hdr, payloadLen U32, payload
        seq, dns, hlen = struct.unpack_from('<IQH', data, off + 1)
        h0 = off + 15; p0 = h0 + hlen
        if p0 + 4 > len(data): break
        plen = struct.unpack_from('<I', data, p0)[0]
        if p0 + 4 + plen > len(data): break
        yield tag, dns, data[h0:p0], data[p0 + 4:p0 + 4 + plen]
        off = p0 + 4 + plen
    if off != len(data):
        raise SystemExit('capdecode: %s: truncated capture (record at offset %d runs past the end)' % (path, off))


def zerodecode(b):
    out = bytearray(); i = 0
    while i < len(b):
        if b[i] == 0 and i + 1 < len(b):
            out += b'\x00' * b[i + 1]; i += 2
        else:
            out.append(b[i]); i += 1
    return bytes(out)


def message(pkt):
    """-> (freq, num, body) of an LLUDP datagram, or None."""
    if len(pkt) < 7: return None
    # Byte 5 (plain) counts extra-header bytes AFTER the message number, inside the
    # zero-coded part: decode first, read the number, then skip them.
    flags = pkt[0]; extra = pkt[5]; body = pkt[6:]
    if flags & 0x80: body = zerodecode(body)
    if not body: return None
    if body[0] != 0xFF: w, freq, num = 1, 'High', body[0]
    elif len(body) > 1 and body[1] != 0xFF: w, freq, num = 2, 'Medium', body[1]
    elif len(body) > 3: w, freq, num = 4, 'Low', struct.unpack('>H', body[2:4])[0]
    else: return None
    if len(body) < w + extra: return None
    return freq, num, body[w + extra:]


def bits7(b, i):
    """TextureEntry face bitfield: 7 bits per byte, high bit = more."""
    v = 0
    while i < len(b):
        c = b[i]; i += 1; v = (v << 7) | (c & 0x7F)
        if not (c & 0x80): break
    return v, i


def te_section(b, i, size, nfaces):
    """One TE section: default value then (facemask, value) pairs, 0-terminated -> per-face list, next offset."""
    if i + size > len(b): return None, len(b)
    vals = [b[i:i + size]] * nfaces; i += size
    while i < len(b):
        mask, i = bits7(b, i)
        if mask == 0: break
        v = b[i:i + size]; i += size
        for f in range(nfaces):
            if mask & (1 << f): vals[f] = v
    return vals, i


def parse_te(b, nfaces=8):
    faces = [dict() for _ in range(nfaces)]
    i = 0
    for name, size in (('tex', 16), ('color', 4), ('ss', 4), ('st', 4), ('os', 2), ('ot', 2), ('rot', 2), ('bump', 1), ('media', 1), ('glow', 1), ('mat', 16)):
        vals, i = te_section(b, i, size, nfaces)
        if vals is None: break
        for f in range(nfaces): faces[f][name] = vals[f]
    out = []
    for f in faces:
        if 'tex' not in f: continue
        c = f.get('color', b'\x00\x00\x00\x00')
        d = {'tex': f['tex'].hex()[:8], 'alpha': round(1 - c[3] / 255.0, 3) if len(c) == 4 else None,
             'rgb': tuple(255 - x for x in c[:3]) if len(c) == 4 else None}
        if 'bump' in f and f['bump']: d['fullbright'] = bool(f['bump'][0] & 0x20); d['shiny'] = (f['bump'][0] >> 6) & 3
        if 'glow' in f and f['glow']: d['glow'] = round(f['glow'][0] / 255.0, 3)
        if 'media' in f and f['media']: d['media'] = f['media'][0]
        if 'ss' in f and len(f['ss']) == 4: d['rep'] = (round(struct.unpack('<f', f['ss'])[0], 3), round(struct.unpack('<f', f.get('st', b'\0\0\0\0'))[0], 3))
        if 'mat' in f and f['mat'] and any(f['mat']): d['mat'] = f['mat'].hex()[:8]
        out.append(d)
    return out


def parse_anim(b):
    if not b or len(b) < 16: return None
    mode, face, sx, sy = b[0], struct.unpack('b', b[1:2])[0], b[2], b[3]
    start, length, rate = struct.unpack('<fff', b[4:16])
    return {'mode': mode, 'face': face, 'sx': sx, 'sy': sy, 'start': round(start, 3), 'len': round(length, 3), 'rate': round(rate, 3)}


def anim_class(a):
    m = a['mode']
    if not m & 0x01: return 'OFF'
    if m & 0x20: return 'rotate' + ('-smooth' if m & 0x10 else '-stepped')
    if m & 0x40: return 'scale' + ('-smooth' if m & 0x10 else '-stepped')
    if m & 0x10: return 'scroll-smooth'
    return 'frame-atlas'


def our_support(a):
    """What our consumers do with it (app/TextureAnimationFrame.hs mode49, app/TextureAtlasFrame.hs mode3, default-OFF)."""
    c = anim_class(a)
    if c == 'OFF': return 'n/a'
    if a['mode'] == 0x31: return 'ANIMATED (rotate consumer, mode49)'
    if a['mode'] == 0x03 and (a['sx'], a['sy']) in ((4, 4), (2, 3), (4, 2)): return 'atlas consumer (DEFAULT-OFF -> drawn static, whole sheet)'
    if c == 'frame-atlas': return 'NOT COVERED (frame atlas mode %#x grid %dx%d) -> static, whole sheet' % (a['mode'], a['sx'], a['sy'])
    return 'NOT COVERED (%s) -> static' % c


def parse_light(ep):
    """ExtraParams blob (count U8 + typed entries) -> light dict or None."""
    if not ep: return None
    n = ep[0]; i = 1
    for _ in range(n):
        if i + 6 > len(ep): break
        t, sz = struct.unpack_from('<HI', ep, i); i += 6
        blk = ep[i:i + sz]; i += sz
        if t == 0x20 and len(blk) >= 16:
            r, g, b_, a = blk[0], blk[1], blk[2], blk[3]
            radius, cutoff, falloff = struct.unpack_from('<fff', blk, 4)
            return {'rgb': (r, g, b_), 'intensity': round(a / 255.0, 3), 'radius': round(radius, 2), 'falloff': round(falloff, 2)}
    return None


def var1(b, i): n = b[i]; return b[i + 1:i + 1 + n], i + 1 + n
def var2(b, i): n = struct.unpack_from('<H', b, i)[0]; return b[i + 2:i + 2 + n], i + 2 + n


def parse_full_block(b, i):
    s = i
    lid = struct.unpack_from('<I', b, i)[0]; pcode = b[i + 25]
    scale = struct.unpack_from('<fff', b, i + 28)
    od, i = var1(b, i + 40)
    pos = struct.unpack_from('<fff', od, 16 if len(od) == 76 else 0) if len(od) >= 12 else None
    parent = struct.unpack_from('<I', b, i)[0]; i += 8 + 23
    te, i = var2(b, i); ta, i = var1(b, i); _nv, i = var2(b, i); _data, i = var2(b, i)
    _text, i = var1(b, i); i += 4; _media, i = var1(b, i); _ps, i = var1(b, i); ep, i = var1(b, i)
    i += 16 + 16 + 4 + 1 + 4 + 1 + 12 + 12
    return {'lid': lid, 'uuid': b[s + 5:s + 21].hex(), 'pcode': pcode, 'scale': scale, 'pos': pos, 'parent': parent, 'te': te, 'anim': ta, 'ep': ep}, i


def cstr_end(b, i):
    j = b.index(0, i); return j + 1


def parse_compressed(d):
    lid = struct.unpack_from('<I', d, 16)[0]; pcode = d[20]
    scale = struct.unpack_from('<fff', d, 28); pos = struct.unpack_from('<fff', d, 40)
    spec = struct.unpack_from('<I', d, 64)[0]; i = 84
    if spec & 0x80: i += 12
    parent = 0
    if spec & 0x20: parent = struct.unpack_from('<I', d, i)[0]; i += 4
    if spec & 0x02: i += 1
    elif spec & 0x01: n = struct.unpack_from('<I', d, i)[0]; i += 4 + n
    if spec & 0x04: i = cstr_end(d, i) + 4
    if spec & 0x200: i = cstr_end(d, i)
    if spec & 0x08: i += 86
    ep_start = i; n = d[i]; i += 1
    for _ in range(n):
        sz = struct.unpack_from('<I', d, i + 2)[0]; i += 6 + sz
    ep = d[ep_start:i]
    if spec & 0x10: i += 25
    if spec & 0x100: i = cstr_end(d, i)
    i += 23
    tl = struct.unpack_from('<I', d, i)[0]; te = d[i + 4:i + 4 + tl]; i += 4 + tl
    ta = b''
    if spec & 0x40:
        al = struct.unpack_from('<I', d, i)[0]; ta = d[i + 4:i + 4 + al]
    return {'lid': lid, 'uuid': d[0:16].hex(), 'pcode': pcode, 'scale': scale, 'pos': pos, 'parent': parent, 'te': te, 'anim': ta, 'ep': ep}


def objects(cap):
    """Yield (t_seconds, regionHandle, obj) for every decodable full/compressed object update the viewer RECEIVED."""
    bad = 0
    for tag, dns, hdr, payload in records(cap):
        if tag != 0x00: continue
        m = message(payload)
        if not m or m[0] != 'High' or m[1] not in (12, 13): continue
        body = m[2]
        try:
            rh = struct.unpack_from('<Q', body, 0)[0]; n = body[10]; i = 11
            for _ in range(n):
                if m[1] == 12:
                    o, i = parse_full_block(body, i)
                else:
                    _uf = struct.unpack_from('<I', body, i)[0]
                    dl = struct.unpack_from('<H', body, i + 4)[0]
                    o = parse_compressed(body[i + 6:i + 6 + dl]); i += 6 + dl
                yield dns / 1e9, rh, o
        except Exception:
            bad += 1
    if bad: print('# undecodable messages: %d' % bad)


def fmtpos(p): return '(%.1f,%.1f,%.1f)' % p if p else '?'


def cmd_anims(cap):
    last = {}
    for t, rh, o in objects(cap):
        a = parse_anim(o['anim'])
        if a: last[(rh, o['lid'])] = (t, o, a)
    rows = collections.Counter(); print('== texture-animated objects (last state): %d' % len(last))
    for (rh, lid), (t, o, a) in sorted(last.items(), key=lambda kv: kv[1][0]):
        faces = parse_te(o['te'])
        fi = a['face'] if a['face'] >= 0 else None
        fdesc = faces[fi] if (fi is not None and fi < len(faces)) else (faces[0] if faces else {})
        rows[(anim_class(a), our_support(a))] += 1
        print('lid=%d region=%x pos=%s parent=%d pcode=%d mode=%#04x(%s) face=%s grid=%dx%d start=%s len=%s rate=%s :: %s :: face %s' % (
            lid, rh, fmtpos(o['pos']), o['parent'], o['pcode'], a['mode'], anim_class(a), a['face'], a['sx'], a['sy'],
            a['start'], a['len'], a['rate'], our_support(a), fdesc))
    print('== by class / our handling')
    for (c, s), n in rows.most_common(): print('  %4d  %-14s %s' % (n, c, s))


def cmd_lights(cap):
    hist = collections.defaultdict(list)
    for t, rh, o in objects(cap):
        lt = parse_light(o['ep']); faces = parse_te(o['te'])
        sig = (str(lt), tuple((f.get('glow'), f.get('rgb'), f.get('alpha'), f.get('fullbright'), f.get('tex')) for f in faces))
        h = hist[(rh, o['lid'])]
        if not h or h[-1][1] != sig: h.append((t, sig, o, lt))
    ch = [(k, v) for k, v in hist.items() if len(v) >= 3]
    print('== objects whose light/glow/colour/texture state changed >= 2 times: %d' % len(ch))
    for (rh, lid), v in sorted(ch, key=lambda kv: -len(kv[1]))[:60]:
        dts = [round(v[i + 1][0] - v[i][0], 2) for i in range(len(v) - 1)]
        o = v[-1][2]
        print('lid=%d region=%x pos=%s states=%d over %.0fs median-interval=%ss light=%s' % (
            lid, rh, fmtpos(o['pos']), len(v), v[-1][0] - v[0][0], sorted(dts)[len(dts) // 2] if dts else '-', v[-1][3]))


def cmd_near(cap, x, y, z, r):
    last = {}
    for t, rh, o in objects(cap):
        if o['pos'] and o['parent'] == 0 and math.dist(o['pos'], (x, y, z)) <= r: last[(rh, o['lid'])] = (t, o)
    print('== root objects within %.0f m of (%.1f,%.1f,%.1f): %d' % (r, x, y, z, len(last)))
    for (rh, lid), (t, o) in sorted(last.items(), key=lambda kv: math.dist(kv[1][1]['pos'], (x, y, z))):
        a = parse_anim(o['anim'])
        print('lid=%d pos=%s scale=%s pcode=%d anim=%s light=%s faces=%s' % (
            lid, fmtpos(o['pos']), tuple(round(s, 2) for s in o['scale']), o['pcode'], (anim_class(a), a) if a else None,
            parse_light(o['ep']), parse_te(o['te'])[:4]))


if __name__ == '__main__':
    if len(sys.argv) < 3: sys.exit('usage: capdecode.py <cap> anims | lights | near X Y Z R')
    cap, cmd = sys.argv[1], sys.argv[2]
    try:
        if cmd == 'anims': cmd_anims(cap)
        elif cmd == 'lights': cmd_lights(cap)
        elif cmd == 'near': cmd_near(cap, *map(float, sys.argv[3:7]))
    except OSError as e:
        sys.exit('capdecode: %s: %s' % (cap, e.strerror or e))
