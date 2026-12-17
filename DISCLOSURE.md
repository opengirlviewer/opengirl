# Disclosure: how some modules were written

OpenGirl is written from **public protocol documentation, our own network captures and observed behaviour**. This file
lists the places where that was not the whole story, so nobody has to dig for them.

**The history, briefly.**
- Until **2026-08-21** the project's written rule allowed a contributor to *read* another viewer's source (the Second
  Life Viewer and Firestorm, both LGPL-2.1) to identify protocol facts, provided nothing was copied.
- An internal audit on **2026-08-17** found no reference-viewer source text in `src/`, `app/` or `engine/`: no licence
  header and no verbatim lines. It did find modules whose comments say they were ported from, matched against, or
  checked against those viewers' source.
- On **2026-08-21** the owner withdrew the reading permission. From then until 2026-12-16 all new work was
  clean-room.
- On **2026-12-16** the owner dropped the clean-room rule. OpenGirl is LGPL-2.1 like the code it reads; anything
  taken keeps its copyright notice and a source note (`AGENTS.md` §10).
- We did **not** rewrite or scrub those modules, and their history is kept as it is: the comments below are still in
  the files, word for word. OpenGirl is LGPL-2.1, the same licence as that code, and the credit is in
  `THIRD-PARTY-NOTICES.md`.

"Reference" below means the Second Life Viewer or Firestorm. The tables come from the 2026-08-17 audit, our own grep of
2026-12-13, and an outside review of the release tree on 2026-12-16 that grepped for those viewers' file, function and
class names.

## The modules

| file | what its record says |
|---|---|
| `src/LLMessage/PatchCode.hs`, `src/LLMessage/PatchDCT.hs` | terrain patch decoding; the headers call these a port of the Second Life viewer's terrain decoder |
| `src/LLMessage/Properties.hs` | one QuickCheck property justified by the reference decoder |
| `src/LLCommon/Types.hs` | type aliases and constants, described as an exact port of the viewer's constant headers |
| `src/Viewer/MeshCache.hs` | mesh LOD thresholds, attachment overrides and one vertex step cite reference source lines |
| `src/Viewer/Skeleton.hs` | skeleton tables come from Linden's data files (credited separately); a parsing convention was checked against reference source |
| `src/Viewer/VisualParams.hs` | the driver-parameter cascade is described as matching the reference implementation |
| `src/Viewer/UdpCircuit.hs` | about twenty comment lines (wire codes, flag handling, control bits, terrain and object update paths) cite reference files or behaviour; the rest of the module is built from the public message template |
| `src/Viewer/AnimationState.hs`, `src/Viewer/EEPParser.hs`, `engine/mesh_cache.cpp`, `engine/draw_builder.cpp` | one constant or default each, named after a reference value (`engine/draw_builder.cpp` is also in the soft-alpha row below) |
| `src/Viewer/Foliage.hs` | the tree generator follows a design spec that was written from reference source |
| `src/Viewer/MeshDecode.hs`, `src/Viewer/CallbackWiring.hs` | code sites traced from source notes |
| `src/Viewer/TextureEntry.hs`, `src/Viewer/HttpThrottle.hs`, `src/Viewer/Frame/MeshEviction.hs`, `src/Audio/WorkerMain.hs` | behaviour described as "like the reference viewer"; method not recorded |
| `src/Viewer/Scout.hs` | one comment about how a reference viewer reads one map field |
| `src/LL*/` (125 modules) | a header line names the reference library file each module replaces. This is the project's map of what it rewrote, not copied code |
| `src/LLCommon/UUID.hs`, `src/LLCommon/LLSDSerialize.hs` | described as exact behavioural matches of the reference types; notes name the reference's own implementation choices (ours differ where stated) |
| `src/Viewer/Skinning/PaletteEngine.hs`, `src/Viewer/Terrain.hs` | three sites each cite reference source lines (joint overrides; terrain patch indexing); found 2026-12-13, after the 08-17 audit |
| `src/Viewer/Volume.hs` | volume tessellation, described as a replacement of the reference volume code; constants and one path cite reference files; found 2026-12-13, after the 08-17 audit |
| `app/OpenGirl.hs` | comments cite reference behaviour or names: mesh visibility, LOD thresholds (the same values as `engine/mesh_cache.cpp` above), a rigged-mesh classifier that names the reference method it agrees with, avatar movement prediction "in the reference style", and the soft-alpha verdict (row below); the other mentions are place names and a dev-build comparison hotkey |
| `engine/shaders/lighting.frag` | two sites cite a reference shader file, one with a line range, for the legacy (non-PBR) lighting formula; other notes compare rendered results with the reference viewers |

## Found by the 2026-12-16 review

These files were in no row before the review. Each names a reference file, function or class in a comment, or says
that it matches reference behaviour. The code was not changed.

| file | what its record says |
|---|---|
| `engine/vb_manager.cpp`, `engine/vb_manager.h`, `engine/ui_render.cpp`, `engine/ui_render.h`, `engine/renderer_api.h`, `engine/vk_engine.cpp`, `include/opengirlH.h` | left from the project's first form, a Vulkan back end and Haskell library that plugged into a reference viewer build: comments name the reference vertex types and vertex-buffer type list the tables stand in for, its immediate-mode render class, and the glue file of that build |
| `src/FSDir.hs`, `src/FSDirIterator.hs`, `src/FSDiskCache.hs`, `src/FSFFI.hs`, `src/FSTypes.hs` | from the same period: replacements of the reference file-system classes, each header naming the class it replaces; one list of asset types is named after a reference header. No built component uses these modules today |
| `src/TransformFFI.hs` | matrix and quaternion helpers; ten comment lines describe each as a replacement of a named reference maths function, or as matching its matrix layout |
| `engine/texture_manager.cpp`, `engine/texture_manager.h`, `engine/draw_builder.cpp`, `engine/draw_builder.h`, `engine/renderer_api.cpp`, `engine/renderer_api.h`, `engine/renderer_c_api.cpp`, `engine/renderer_c_api.h`, `engine/scene_object_manager.cpp`, `engine/shaders/forward.frag` | the soft-alpha texture classifier (dated 2026-07-05): named after the reference viewer's alpha analysis and described as mirroring its rule, including how samples are weighted and the reference alpha pool's minimum-alpha cutoff; the other files refer to the verdict by that name |
| `src/Renderer/MeshBuffersFFI.hs` | one comment describes a per-joint position override as following a named reference method |
| `src/Viewer/SceneFFI.hs` | one comment cites a reference file and line for how a terse texture-entry update is applied |
| `src/Viewer/GUI/PanelState.hs` | one comment names the reference function that scales a coarse-location height byte the same way |
| `src/Viewer/Mesh/HullSerialize.hs`, `src/Viewer/PrimGeom.hs` | one comment each names a reference file: the physics-hull format "as produced by" it, and the box face layout taken from its profile sweep |
| `src/Viewer/TextureCache.hs` | the texture size model is named after a reference image class; the download worker count is described as the reference per-host ceiling; two comments call the tiled-texture detail rule reference parity |
| `engine/resource_manager.cpp` | one comment names the reference image type whose row order a code path assumes |
| `engine/scene_object_manager.cpp` | one comment says children are removed with their parent the way the reference object list does it |
| `engine/vk_engine.cpp` | comments name the reference draw pools where they explain the order of water, blended surfaces and alpha shadows |
| `engine/j2c_decode.h` | names a reference build file in a note about which JPEG 2000 codec the official viewer is licensed to ship. A fact about licensing, not about code |
| `engine/anim_solve.cpp`, `engine/deferred_renderer.cpp`, `engine/mesh_decode.cpp`, `engine/shadow_system.cpp`, `engine/shaders/gbuffer.frag`, `engine/shaders/shadow_alpha.frag`, `engine/shaders/shadow_alpha.vert`, `engine/shaders/water.frag`, `src/Renderer/FFI.hs`, `src/Viewer/Materials.hs`, `src/Viewer/HudPredict.hs`, `src/Viewer/GUI/Panels.hs` | comments say a behaviour matches the reference viewers ("parity", "like the stock viewer"): texture rotate-then-scale order, water drawn before blended surfaces, the shadow cutoff for blended foliage, falling back to a smaller mesh LOD, underwater fog, tiled-texture detail, a toolbar like the reference one. The method (observation or reading) is not recorded |

Many more headers and comments name the Linden Lab file or class a module corresponds to, most of all in `src/LL*/`.
They date from the reimplementation of those libraries. Where such a line carries a date, the review found none later
than 2026-08-21, except one build-file comment about the interop bridge below; most lines carry no date. If you find
a mention that no row covers, tell us and we add the row.

## Observation and interop

| file | what its record says |
|---|---|
| `src/OracleCompare.hs`, `app/OracleCompare.hs`, `src/Viewer/GeometryOracle.hs`, `test/Main.hs` | compare OpenGirl's output with a reference viewer's *recorded output* (observation, not source). The recorded data is not in this repository, and the test suite skips that step without it |
| `src/Viewer/Camera.hs`, `src/Viewer/GUI/UnifiedSearch.hs`, `engine/shaders/composite.frag`, `engine/shaders/hud.frag` | **observation only:** camera defaults compared with the reference viewer's settings, a window layout like its search window, and shader notes comparing rendered results |
| `src/Viewer/GUI/MessageWiring.hs` | **interop:** hides a third-party scripted bridge's handshake from local chat, matched on its observed chat lines |

## Shaders that followed published samples

Earlier versions of five shaders (`engine/shaders/fxaa.frag` and the image-based-lighting set `brdf_lut.frag`,
`prefilter_env.frag`, `equirect_to_cube.frag`, `irradiance_convolve.frag`) followed NVIDIA's FXAA 3.11 sample and the
LearnOpenGL tutorials. All five were rewritten from the published papers and definitions before this repository was
published; each file's header says what it was written from. The earlier versions stay in the project's private history.

## Not in this repository

The audit's other items (design notes, API surveys of the reference libraries, an exporter written for the reference
viewer, and comparison data recorded from it) stay in the project's private history. Nothing was deleted from that
history.

Questions about any row: support@opengirlviewer.com.
