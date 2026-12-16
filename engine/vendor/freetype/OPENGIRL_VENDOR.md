# FreeType in OpenGirl (colour emoji)

Vendored 2026-11-05 by lane-ALPHA for colour emoji in the UI (the Segoe UI Emoji font source only; every
other UI font stays on stb_truetype, `engine/overlay_system.cpp`).

- **Release: FreeType 2.15.0** (2026-10-12), the latest stable release on freetype.org at vendoring time.
- **Source:** `https://download.savannah.gnu.org/releases/freetype/freetype-2.15.0.tar.xz`
- **sha256:** `93cd47eb719c325107f2d3cf087d06299e944c3b48a40b55537302304dea1dd5`
- **Signature:** `freetype-2.15.0.tar.xz.sig` from the same directory, "Good signature from Werner Lemberg
  <wl@gnu.org>", key `E30674707856409FF1948010BE6C3AAC63AD8E3F`.
- **Licence:** the FreeType License (FTL), `docs/FTL.TXT` (FreeType is dual-licensed, `LICENSE.TXT`; we use
  the FTL). Its credit line is in the viewer's About panel.

## What is here, unmodified from the tarball
`LICENSE.TXT`, `README`, `docs/FTL.TXT`, `include/` (all public + internal headers), and the four module
directories the build compiles: `src/base`, `src/sfnt`, `src/truetype`, `src/smooth`. Nothing else from the
tarball (no other font drivers, no autofit / pshinter / psnames / gzip / lzw / bzip2 / svg / sdf, no builds/).

## Ours, not upstream: `opengirl_config/freetype/config/`
Ahead of `include/` on the include path (`engine/CMakeLists.txt`, target `bgh-freetype`), so FreeType's own
`#include <freetype/config/...>` finds these first (FreeType's documented customisation route):
- `ftmodule.h`: the module list = truetype, sfnt, smooth.
- `ftoption.h`: the 2.15.0 file with exactly two options turned OFF, each marked `OPENGIRL`:
  `FT_CONFIG_OPTION_USE_ZLIB` (gzip is not compiled; the WOFF reader would need it at link time) and
  `FT_CONFIG_OPTION_SVG` (no SVG renderer; the ImGui loader asserts on an SVG glyph without one).

## Updating
Replace the five upstream items above from a new signed release, re-copy that release's `ftoption.h` into
`opengirl_config/` and re-apply the two `OPENGIRL` lines, check the module class names in its `ftmodule.h`.
