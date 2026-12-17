# Executable material oracle

This validation-only target exercises the Haskell ViewerAsset cache over a loopback HTTP server, the real decode and FIFO event queue, a verbatim extraction of OpenGirl's event adapter, Renderer.FFI, the native material table, both production root-object draw emitters, and Vulkan output. It includes production translation units to reach their internal functions; it does not export test hooks in the shipping engine build.

The generated corpus contains 41 cases plus 70 FIFO pressure materials. It covers omitted and missing textures, stale handles, restoration, actual LRU eviction, material isolation, emissive strength/defaults, base factors, alpha OPAQUE/BLEND/MASK, normal/MR/occlusion factors, transformed stripe textures, repeat/clamp/mirror samplers, and malformed/overflow rejection. GLB is explicitly a rejected-format control for the existing ViewerAsset JSON endpoint. Distinct occlusion images remain a coherent-fallback control, not supported separate bindings. Attachment/linked-child legacy policy is outside the root PBR lane exercised here.

Build from the repo root with CMake, Ninja and clang++ (for example the one in GHC's MinGW toolchain). The build directory sits inside the gitignored `dist-newstyle`:

```powershell
cmake -S engine/tests/material_oracle -B dist-newstyle/material-oracle -G Ninja -DCMAKE_BUILD_TYPE=Release -DCMAKE_CXX_COMPILER=<ghc-dir>/mingw/bin/clang++.exe -DBGH_GIT_SHA=<validation-commit>
cmake --build dist-newstyle/material-oracle --target material-oracle --parallel 4
# then build the Haskell driver, tools/material_oracle.hs (no build script for it ships in this tree; see the response-file note below)
python tools/material_oracle_corpus.py generate <new-corpus-directory>
powershell -File tools/run_material_oracle.ps1 -Build dist-newstyle/material-oracle -Corpus <corpus> -Output <new-evidence-directory>
python tools/material_oracle_pixels.py <evidence> <corpus>
```

The Haskell response file pins the package identities installed on the machine it was made on, including the selected HTTP package family. It is not a portable package solver. The driver directly compiles 22 modules and uses the existing UI-only stubs; material/texture/renderer functions are real. Runtime requires the Vulkan loader, OpenJPEG, and their transitive DLLs. Archive their hashes. Copy shaders and dependencies into a dedicated run directory; never overwrite a retained production evidence root.

The run wrapper acquires the existing shared benchmark lease, serves generated material bytes only on 127.0.0.1, runs a bounded native window, and stops its own server afterward. No viewer login or owner credentials are involved. Texture queue processing occurs once per frame, matching production; repeated drains inside one frame are invalid test setup.

The independent pixel oracle uses fixed projected cell centers, color dominance, transform/sampler stripe predictions, inter-phase isolation, and restoration. Under total eviction the pre-existing cached legacy material can render white; compare it to the explicit coherent-fallback control, not an assumed absent draw. Factor-only PBR must retain its hue through that eviction.

Behavioral controls:
- driver modes `drop-upsert`, `zero-emissive`, `alias-material`, `drop-remove` must fail their event/table/route checks;
- `material_oracle_native_mutants.py` creates one-edit copies of draw_builder.cpp outside the production tree;
- configure `ORACLE_DRAW_BUILDER_SOURCE` to a generated copy to test dropped residency or emissive binding;
- dropped emissive binding passes the table/FFI checks but must fail the GPU RGB and stripe controls;
- reset `ORACLE_DRAW_BUILDER_SOURCE` to empty and rebuild before ordinary validation.

Production fix: absent baseColorTexture is a white multiplier, so valid factor-only PBR must retain its authored factors. Referenced but unresident base/channel textures retain the existing coherent fallback. Baseline and fixed GPU artifacts are retained separately in the 2026-09-05 evidence packet. Production branches contain the small resolver fix and census update; this directory and the executable oracle tools belong to the validation branch.
