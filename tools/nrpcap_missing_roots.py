"""Missing linkset roots census for an nrpcap capture (stdlib only).

Counts linkset roots that child objects reference (parent lid != 0) but that
never arrive as a full/compressed ObjectUpdate, the child prims stranded by
them, and how many of those roots the viewer asked for (RequestMultipleObjects).
Gate for the [PARENT-REQ] fix (2026-09-09): roots-missing should fall to ~0.

usage: nrpcap_missing_roots.py <capture.nrpcap>
"""
import sys, struct, collections
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
import nrpcap_avatar_audit as A

def records(path):
    """iter_capture, but a missing, unreadable or malformed capture ends the run with one line naming it."""
    try: yield from A.iter_capture(Path(path))
    except (A.AuditError, OSError) as e: sys.exit(f"nrpcap_missing_roots: {path}: {e.strerror if isinstance(e, OSError) and e.strerror else e}")

def main(path):
    known_at = {}; req_at = {}; parents = collections.Counter(); parents_first = {}; frame = 0
    n_full = n_comp = n_req = 0
    for kind, meta, payload in records(path):
        if kind == 'FRAME':
            frame = meta['frame']; continue
        if kind == 'UDP_SEND':
            try: op, body = A.decode_packet(payload)
            except A.AuditError: continue
            if op == 'Medium3':
                n_req += 1
                try:
                    for lid in A.parse_request_multiple_objects(body): req_at.setdefault(lid, frame)
                except Exception: pass
            continue
        if kind != 'UDP_RECV': continue
        try: op, body = A.decode_packet(payload)
        except A.AuditError: continue
        try:
            if op == 'High13':
                n_comp += 1
                count = body[10]; off = 11
                for _ in range(count):
                    length = A.u16(body, off + 4); blob = body[off + 6:off + 6 + length]; off += 6 + length  # UpdateFlags U32 + Variable2 (U16 len)
                    lid = A.u32(blob, 16); known_at.setdefault(lid, frame)
                    special = A.u32(blob, 64); o = 84
                    if special & 0x80: o += 12
                    if special & 0x20:
                        p = A.u32(blob, o); parents[p] += 1; parents_first.setdefault(p, frame)
            elif op == 'High12':
                n_full += 1
                count = body[10]; data = body[11:]
                for _ in range(count):
                    lid = A.u32(data, 0); known_at.setdefault(lid, frame)
                    off = A.skip_var1(data, 40, "ObjectData"); p = A.u32(data, off)
                    if p: parents[p] += 1; parents_first.setdefault(p, frame)
                    _obj, data = A.parse_full_block(data, frame, 0)
        except Exception:
            pass
    missing = [p for p in parents if p not in known_at]
    stranded = sum(parents[p] for p in missing)
    answered = [l for l in req_at if l in known_at and known_at[l] >= req_at[l]]
    print(f"objects received: {len(known_at)}  (ObjectUpdate packets {n_full}, compressed {n_comp})")
    print(f"roots referenced by children: {len(parents)}")
    print(f"roots MISSING (never received): {len(missing)}  -> child prims stranded: {stranded}")
    print(f"  of the missing roots, requested via RequestMultipleObjects: {sum(1 for p in missing if p in req_at)}")
    print(f"RequestMultipleObjects packets: {n_req}; distinct lids requested: {len(req_at)}; answered after request: {len(answered)}; never arrived: {sum(1 for l in req_at if l not in known_at)}")
    if missing:
        top = sorted(missing, key=lambda p: -parents[p])[:10]
        print("  worst missing roots (lid: children, first-ref frame):", [(p, parents[p], parents_first[p]) for p in top])

if __name__ == '__main__':
    if len(sys.argv) < 2: sys.exit("usage: nrpcap_missing_roots.py <capture.nrpcap>")
    main(sys.argv[1])
