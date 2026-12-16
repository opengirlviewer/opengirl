# nrpcap_giants.py — find oversized objects in a capture

Walks every ObjectUpdate (full and compressed) in a `.nrpcap`, then prints objects
whose largest scale is 24 m or more, with position, distance to a reference point,
parent, pcode and first/last frame seen, and the parents with the most children.
Useful when a scene has a huge prim or linkset that dominates culling or upload cost.

```
python tools/nrpcap_giants.py CAPTURE.nrpcap [X Y Z]
```

- `X Y Z` is the reference point in region metres (normally where the avatar logged
  in). Without it the script uses the spawn point of the capture it was written for.
- Needs `nrpcap_avatar_audit.py` beside it (imported for packet decoding).
- Python 3, standard library only. **Config:** none.
