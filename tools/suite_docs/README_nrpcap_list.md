# nrpcap_list.py — list what is inside a network capture

Reads a `.nrpcap` file (the viewer's network-replay capture) and prints what it
holds. It is also the reference parser: other readers import its header and record
layout. Python 3, standard library only, any OS.

```
python tools/nrpcap_list.py CAPTURE.nrpcap            # counts and bytes per stream (default)
python tools/nrpcap_list.py CAPTURE.nrpcap --records  # one line per record
python tools/nrpcap_list.py CAPTURE.nrpcap --idx      # the sidecar CAPTURE.nrpcap.idx frame index
```

- **Streams:** `UDP_RECV`, `UDP_SEND`, `HTTP_REQ`, `HTTP_RESP`, `EQG_EVENT`, plus `FRAME` markers.
- **Exit codes:** 0 clean parse, 1 malformed file, 2 file missing.
- **Format spec:** `memory/project_network_replay_capture_format_spec_v1.md`.
- **Config:** none needed; the capture path is the only input.
- **Sealed captures:** recordings from the capture build seal their asset bodies to the recording PC. The lister
  needs no key: `--records` shows a sealed body's plaintext size, its content type and `sealed`, and `--summary` adds
  one line (key fingerprint, sealed responses, plaintext bytes). It reads lengths and content types only, never a body.

A capture holds raw session traffic. See "Captures are private" in `tools/SUITE.md`.
