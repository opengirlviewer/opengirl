# nrpcap_avatar_audit.py — did each avatar's body data arrive and get fetched?

Reads raw capture records (not draw or render events, so an early failure is still
visible) and classifies each target avatar: was its object delivered, were its
mesh children seen, did the viewer show intent to fetch their meshes. Output is a
JSON report of per-avatar classifications.

```
# one avatar, by UUID and local id
python tools/nrpcap_avatar_audit.py CAPTURE.nrpcap --target UUID:LID --checkpoint 600

# every avatar a launch census flagged, plus an independent mesh-fetch ledger
python tools/nrpcap_avatar_audit.py CAPTURE.nrpcap \
    --census-jsonl launch_census.jsonl --target-class no-rigged-body \
    --checkpoint 600 --mesh-fetch-ledger CAPTURE.meshfetch.jsonl --json out.json
```

- `--checkpoint N` is the capture frame at which to judge (required).
- `--target-class` picks which census population becomes targets.
- **Exit codes:** 0 clean parse (classifications are data, not failures); 1 malformed
  capture or no targets selected.
- **Self-test:** `python tools/nrpcap_avatar_audit_test.py` builds synthetic captures
  and checks positive and negative cases; prints `PASS` when all hold.
- Python 3, standard library only. **Config:** none.
- **Sealed captures:** a sealed mesh reply is judged by its plaintext size (stored length minus the seal), so no key
  is needed, and a sealed `<uuid>.mesh.bgs` in the bundle counts as present. A sealed body shorter than its seal is a
  parse error, never a negative size.
