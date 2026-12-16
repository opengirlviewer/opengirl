# nrpcap_missing_roots.py — linkset roots that never arrived

Counts linkset roots that child prims point at (parent local id ≠ 0) but that never
arrive as a full or compressed ObjectUpdate, how many child prims they strand, and
how many of those roots the viewer asked for with RequestMultipleObjects (and
whether the answer came).

```
python tools/nrpcap_missing_roots.py CAPTURE.nrpcap
```

A healthy capture shows "roots MISSING" near 0. Needs `nrpcap_avatar_audit.py`
beside it. Python 3, standard library only. **Config:** none.
