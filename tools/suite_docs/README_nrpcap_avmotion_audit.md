# nrpcap_avmotion_audit.js — avatar motion updates in a capture

Offline audit of ImprovedTerseObjectUpdate traffic: which avatars moved, how often
updates arrived (gap percentiles), and the position precision on the wire. It skips
HTTP and event-queue payloads without loading them, so it is quick on large captures.

```
bun  tools/nrpcap_avmotion_audit.js CAPTURE.nrpcap [--json result.json]
node tools/nrpcap_avmotion_audit.js CAPTURE.nrpcap [--json result.json]
```

Runs under Bun or Node (22 tested). Packet offsets mirror `nrpcap_avatar_audit.py`.
**Config:** none.
