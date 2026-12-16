# sample_cache_prov.ps1 — record asset-cache size for run provenance

Counts files and total size of the viewer's asset cache and exports them as
`OPENGIRL_PROV_CACHE_FILES`, `OPENGIRL_PROV_CACHE_GB` and `OPENGIRL_PROV_CACHE_DIR`.
The viewer stamps these on line 1 of every perf CSV, so a cold-cache run can be told
from a warm one. Unset (not zero) when no cache is found, so the stamp reads MISSING.

Dot-source it before launching the viewer, so the variables land in your session:

```
. tools\sample_cache_prov.ps1                      # uses the suite config
. tools\sample_cache_prov.ps1 <other-checkout>    # look under another checkout
. tools\sample_cache_prov.ps1 -CacheDir <folder>    # sample exactly this folder
```

It prefers the cache in the exe folder (the viewer's working folder, where it really
writes), falls back to `<repo>\cache`, and always prints which one it chose.
**Config keys used:** `BG_REPO_ROOT`, `BG_VIEWER_BUILD_DIR`, `BG_ASSET_CACHE_DIR`.
