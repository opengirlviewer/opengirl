import sys, struct, math, os
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))   # the sibling of THIS copy (tools root = own folder)
import nrpcap_avatar_audit as A
from pathlib import Path
from collections import defaultdict
if len(sys.argv) < 2: sys.exit("usage: nrpcap_giants.py <capture.nrpcap> [loginX loginY loginZ]")
cap = Path(sys.argv[1]); LOGIN=(float(sys.argv[2]), float(sys.argv[3]), float(sys.argv[4])) if len(sys.argv)>4 else (89.0,197.0,1561.0)
objs = {}   # local_id -> dict
frame=0
def rec(lid, uuid, pcode, parent, scale, pos, opcode, frame):
    d=objs.get(lid)
    if d is None: d={'uuid':uuid,'pcode':pcode,'parent':parent,'scale':scale,'pos':pos,'first':frame,'last':frame,'n':0,'op':opcode}
    d['n']+=1; d['last']=frame
    if scale and max(scale)>0: d['scale']=scale
    if pos: d['pos']=pos
    if parent: d['parent']=parent
    objs[lid]=d
def full_blocks(payload, frame):
    count=payload[10]; rest=payload[11:]
    for i in range(count):
        data=rest
        lid=A.u32(data,0); uuid=A.uuid_text(data,5); pcode=data[25]
        scale=struct.unpack_from('<3f',data,28)
        odl=data[40]; od=data[41:41+odl]
        pos=None
        if odl==60 or odl==76: pos=struct.unpack_from('<3f',od,0)
        elif odl==32 or odl==48: pos=None   # 16-bit compressed forms; skip
        off=A.skip_var1(data,40,"ObjectData"); parent=A.u32(data,off)
        obj,rest=A.parse_full_block(data,frame,0)
        rec(lid,uuid,pcode,parent,scale,pos,'full',frame)
def compressed_blocks(payload, frame):
    count=payload[10]; off=11
    for i in range(count):
        length=A.u16(payload,off+4); blob=payload[off+6:off+6+length]; off+=6+length  # UpdateFlags U32 + Variable2 (U16 len)
        uuid=A.uuid_text(blob); lid=A.u32(blob,16); pcode=blob[20]
        scale=struct.unpack_from('<3f',blob,28); pos=struct.unpack_from('<3f',blob,40)
        special=A.u32(blob,64); o=84
        if special&0x80: o+=12
        parent=A.u32(blob,o) if special&0x20 else 0
        rec(lid,uuid,pcode,parent,scale,pos,'compressed',frame)
def records(cap):
    """iter_capture, but a missing, unreadable or malformed capture ends the run with one line naming it."""
    try: yield from A.iter_capture(cap)
    except (A.AuditError, OSError) as e: sys.exit(f"nrpcap_giants: {cap}: {e.strerror if isinstance(e, OSError) and e.strerror else e}")
n_full=n_comp=0
for kind, meta, payload in records(cap):
    if kind=='FRAME': frame=meta['frame']; continue
    if kind!='UDP_RECV': continue
    try: name, body = A.decode_packet(payload)
    except A.AuditError: continue
    try:
        if name=='High12': full_blocks(body, frame); n_full+=1
        elif name=='High13': compressed_blocks(body, frame); n_comp+=1
    except (A.AuditError, struct.error, IndexError) as e:
        pass
print(f"objects seen: {len(objs)}  (ObjectUpdate packets {n_full}, compressed {n_comp})")
PC={9:'prim',47:'avatar',95:'tree',255:'newtree',96:'grass',96+0:'grass'}
big=[(max(d['scale']),lid,d) for lid,d in objs.items() if d['scale'] and max(d['scale'])>=24 and d['pcode']!=47]
big.sort(reverse=True)
print(f"\nobjects with max scale >= 24 m: {len(big)}")
print(f"{'maxScale':>8s} {'scale xyz':>22s} {'pos (region)':>26s} {'dist to login':>13s} {'parent':>7s} {'pcode':>5s} {'mesh?':>5s} first..last  uuid")
for s,lid,d in big[:40]:
    p=d['pos']; dist=math.dist(p,LOGIN) if p else float('nan')
    ps=f"({p[0]:.0f},{p[1]:.0f},{p[2]:.0f})" if p else "?"
    print(f"{s:8.1f} {str(tuple(round(x,1) for x in d['scale'])):>22s} {ps:>26s} {dist:13.0f} {d['parent']:7d} {d['pcode']:5d} {'':5s} {d['first']:5d}..{d['last']:<5d} {d['uuid']}")
# children of giant parents (interior items)
par=defaultdict(int)
for lid,d in objs.items():
    if d['parent']: par[d['parent']]+=1
print("\nparents with the most children (interior/linksets):")
for p,c in sorted(par.items(), key=lambda kv:-kv[1])[:8]:
    d=objs.get(p); print(f"  parent lid {p}: {c} children; parent scale {tuple(round(x,1) for x in d['scale']) if d else '?'} pos {tuple(round(x) for x in d['pos']) if d and d['pos'] else '?'} uuid {d['uuid'] if d else '?'}")
