# Third-Party Notices

This product includes third-party software components. The notices and licenses
below are provided as required by the respective licenses.

## What the Windows kit ships

Beside our own programs `opengirl.exe` and `dj-broadcast-worker.exe` and our own engine library
`sl-engine-dll.dll`, the viewer kit contains the third-party DLLs below, all unmodified. Licence texts
too long to reproduce in this file are in the `licenses/` folder, which ships with it.

| File | Component | Version | Licence | Full licence text |
|------|-----------|---------|---------|-------------------|
| `libmpg123-0.dll` | mpg123 | 1.32.10 | LGPL-2.1 | `licenses/mpg123-1.32.10-COPYING.txt` |
| `libc++.dll` | LLVM libc++ and libc++abi | 14.0.6 | Apache-2.0 WITH LLVM-exception | `licenses/LLVM-LICENSE.txt` |
| `libunwind.dll` | LLVM libunwind | 14.0.6 | Apache-2.0 WITH LLVM-exception | `licenses/LLVM-LICENSE.txt` |
| `libgcc_s_seh-1.dll` | GCC runtime library (libgcc) | GCC 15.2.0, MSYS2 build | GPL-3.0-or-later WITH GCC-exception-3.1 | `licenses/GPL-3.0.txt`, `licenses/GCC-RUNTIME-LIBRARY-EXCEPTION-3.1.txt` |
| `libwinpthread-1.dll` | mingw-w64 winpthreads | (mingw-w64) | MIT, with a BSD-style part | in this file |
| `openjp2.dll` | OpenJPEG | 2.5.3 | BSD-2-Clause | in this file |

It also ships one font, unmodified:

| File | Font | Version | Licence | Full licence text |
|------|------|---------|---------|-------------------|
| `fonts/Inter.ttf` | Inter (variable) | 4.001 | OFL-1.1 | `licenses/OFL-1.1.txt` |

`vulkan-1.dll` is not shipped: it is installed with the graphics driver.

### Built into our own files

These components are compiled or linked into our own programs and engine library, not shipped as
separate files:

| Component | Version | Inside | Licence | Full licence text |
|-----------|---------|--------|---------|-------------------|
| GHC runtime system and Haskell libraries | GHC 9.12.2 | `opengirl.exe`, `dj-broadcast-worker.exe` | per package: BSD-3-Clause, BSD-2-Clause, MIT, ISC, Zlib | `licenses/HASKELL-PACKAGES.txt` |
| zlib | 1.3.2 | `opengirl.exe`, `dj-broadcast-worker.exe` | Zlib | in this file |
| libffi | 3.3 | `opengirl.exe`, `dj-broadcast-worker.exe` | MIT | in this file |
| mingw-w64 runtime | (mingw-w64) | `opengirl.exe`, `dj-broadcast-worker.exe`, `sl-engine-dll.dll` | ZPL-2.1, with other parts | `licenses/mingw-w64-runtime-COPYING.txt` |
| miniaudio | 0.11.25 | `opengirl.exe` | public domain or MIT-0 | in this file |
| stb_vorbis | 1.25, 2026-12-08 | `opengirl.exe` | MIT or public domain | in this file |
| Dear ImGui | 1.92.7 WIP (docking) | `sl-engine-dll.dll` | MIT | `licenses/ImGui-LICENSE.txt` |
| stb_image, stb_truetype, stb_rect_pack, stb_textedit | 2.30, 1.26, 1.01, 1.14 | `sl-engine-dll.dll`; stb_image also in `opengirl.exe` | MIT or public domain | in this file |
| FreeType | 2.15.0 | `sl-engine-dll.dll` | FreeType License (FTL) | `licenses/FreeType-FTL.txt` |
| RenderDoc in-application API header | (header only) | `sl-engine-dll.dll` | MIT | in this file |
| cgltf (with the jsmn JSON tokenizer inside it) | 1.15 | `sl-engine-dll.dll` | MIT | in this file |
| crypton C code (from 8 upstream projects) | crypton 1.1.3 | `opengirl.exe` | BSD-2-Clause, BSD-3-Clause, MIT, CC0-1.0, public domain (per part) | in this file |
| xxHash (bundled in the Haskell package hashable 1.5.1.0) | 0.8.3 | `opengirl.exe` | BSD-2-Clause | in this file |
| Dear ImGui built-in fonts: ProggyClean, ProggyForever (minimal) | as in Dear ImGui 1.92.7 WIP | `sl-engine-dll.dll` | MIT | in this file |
| Vulkan headers (Khronos Group) | Vulkan SDK headers | `sl-engine-dll.dll` | Apache-2.0 | `licenses/Apache-2.0.txt` |
| Ground mix of the Second Life viewer (ported, changed) | commit 6ecec638 | `sl-engine-dll.dll` (`engine/sl_ground_mix.h`), the engine's shaders (`engine/shaders/terrain_gbuffer.frag`) | LGPL-2.1 | `licenses/LGPL-2.1.txt` |
| AMD FidelityFX Super Resolution 1.0: RCAS sharpening (adapted) | FSR 1.0 | the engine's shaders (`engine/shaders/fsr_rcas.frag`) | MIT | `licenses/MIT-AMD-FidelityFX-FSR.txt` |
| Khronos PBR Neutral tone mapper (adapted, from the glTF Sample Viewer) | (as published) | the engine's shaders (`engine/shaders/composite.frag`) | Apache-2.0 | `licenses/Apache-2.0.txt` |
| ACES filmic tone curve fit (Krzysztof Narkowicz) | (2016) | the engine's shaders (`engine/shaders/composite.frag`) | public domain (CC0) or MIT | in this file |

`opengirl.exe` itself also contains avatar parameter data from the Second Life viewer: see
"Second Life avatar parameter data" below. It contains code ported from that viewer too: see "Second Life
viewer code" below.

### Source code for the LGPL and GPL components

mpg123 and libgcc are free software. Their complete source code for the versions listed above is
available from the projects:

- mpg123 1.32.10: https://www.mpg123.de/download/mpg123-1.32.10.tar.bz2 (project page https://mpg123.org/)
- GCC 15.2.0 (libgcc): https://gcc.gnu.org/ ; the MSYS2 build recipes are at
  https://github.com/msys2/MINGW-packages (package `mingw-w64-gcc`)

mpg123 and libgcc are loaded as separate DLLs, so you may replace either with your own build of a
compatible version.

---

## Second Life viewer: how many particles are shown (Linden Research, Inc.)

`thinWire` and `stepWireShare` in `engine/particle_wire_methods.inc` limit the particles of one source and of all
sources together. The way of thinning (fewer particles per burst, all sources at one common rate) and the two
numbers (4,096 and 8,192, there both for all sources together) are those of
`indra/newview/llviewerpartsource.cpp`, `llviewerpartsim.cpp` and `app_settings/settings.xml` of the Second Life
viewer (https://github.com/secondlife/viewer, commit 6ecec6386d172cf074d7b5ee7cf7ce41a4f3f7d7), written anew in
C++. The limit for a single source is our own.

```
llviewerpartsource.cpp, llviewerpartsim.cpp: Copyright (C) 2010, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1.
```

The full text of that license is in `licenses/LGPL-2.1.txt`.

---

## Second Life's ground mix (Linden Research, Inc.)

`engine/sl_ground_mix.h` is a port of the part of the Second Life viewer that decides which of a region's four ground
pictures shows where, so that sand, grass and rock lie on the same spots as in its Windows build. It is compiled into
`sl-engine-dll.dll`. `engine/shaders/terrain_gbuffer.frag` puts the four pictures together the way that viewer's ground
shader does; it is compiled into `shaders/terrain_gbuffer.frag.spv`, which the viewer loads when it starts.

```
noise.h, noise.cpp, llvlcomposition.cpp, llsurfacepatch.cpp: Copyright (C) 2010, Linden Research, Inc.
llviewerregion.cpp: Copyright (C) 2010-2013, Linden Research, Inc.
terrainF.glsl: Copyright (C) 2007, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1.
```

The originals are at https://github.com/secondlife/viewer, commit 6ecec6386d172cf074d7b5ee7cf7ce41a4f3f7d7; the head of
`engine/sl_ground_mix.h` names each file and what we changed. To use your own version, edit it, build the engine
(`build_engine.sh`) and replace `sl-engine-dll.dll`; for the shader, compile `terrain_gbuffer.frag` with
`glslangValidator -V` and replace `shaders/terrain_gbuffer.frag.spv`.

The full text of the GNU Lesser General Public License version 2.1 is in `licenses/LGPL-2.1.txt`.

---

## Second Life avatar data (Linden Research, Inc.)

`opengirl.exe` contains data from two data files of the Second Life viewer:

- `avatar_lad.xml`: the avatar visual parameter table in `src/Viewer/VisualParamData.hs`, which our script
  `tools/extract_visual_params.py` generates from that file, the shape slider tables in
  `src/Viewer/Avatar/ShapeTable.hs`, which `tools/extract_shape_table.py` generates from it, and the
  attachment point names, joints, positions and rotations in `src/Viewer/Skeleton.hs`; the corners of the
  HUD attachment points in `src/Viewer/HudHit.hs`.
- `avatar_skeleton.xml`: the joint names, parents and positions, and the collision volume scales and
  rotations, in `src/Viewer/Skeleton.hs`.

The rules that turn the slider bytes into these numbers (`src/Viewer/VisualParams.hs`) are ported from the viewer's source, commit
6ecec6386d172cf074d7b5ee7cf7ce41a4f3f7d7: `llquantize.h`, `llpolymorph.cpp`, `llpolyskeletaldistortion.cpp`, `llvoavatar.cpp`.
Copyright (C) 2010, Linden Research, Inc., GNU Lesser General Public License, version 2.1 only.

```
avatar_lad.xml, avatar_skeleton.xml: Copyright Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1.
```

Both files, exactly as Linden Lab publishes them (https://github.com/secondlife/viewer, commit
7cf7086aa95a87aa6eee6c4cfcef1bf9979b835d), are at https://opengirlviewer.com/lgpl/, with a note on how we
checked that they match the tables in OpenGirl.

The full text of the GNU Lesser General Public License version 2.1 is in `licenses/LGPL-2.1.txt`.

---

## Second Life viewer code (Linden Research, Inc.)

These modules of `opengirl.exe` are ported to Haskell from the source code of the Second Life viewer
(https://github.com/secondlife/viewer, commit 7cf7086aa95a87aa6eee6c4cfcef1bf9979b835d):

- `src/Viewer/Avatar/Wearable.hs`, the text a shape is stored as: from `indra/llappearance/llwearable.cpp`.
- `src/Viewer/Avatar/AssetUpload.hs`, sending that text to the server: from `indra/llmessage/llxfer.cpp`,
  `indra/llmessage/llxfermanager.cpp` and `indra/newview/llviewerassetstorage.cpp`.
- `src/Viewer/Avatar/ShapeTable.hs`, the functions that convert a slider's number: from
  `indra/newview/llscrollingpanelparam.cpp`, `indra/llui/llslider.cpp`, `indra/llcommon/llquantize.h` and
  `indra/llappearance/lldriverparam.cpp`.
- `src/Viewer/Avatar/SaveShape.hs`, the order of the steps of a save: from `indra/newview/llagentwearables.cpp`
  and `indra/newview/llpaneleditwearable.cpp`.

```
Copyright (C) 2010, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1.
```

Comments in the modules say where they differ from the original. The full licence text is in
`licenses/LGPL-2.1.txt`.

---

## Second Life viewer: how high an avatar stands (Linden Research, Inc.)

`src/Viewer/Avatar/RootLift.hs` (with its part in `src/Viewer/PrimGeom.hs` and `engine/scene_resolve.cpp`) is
ported from two files of the Second Life viewer (https://github.com/secondlife/viewer, commit
7cf7086aa95a87aa6eee6c4cfcef1bf9979b835d): the body size computation in
`indra/llappearance/llavatarappearance.cpp` (`computeBodySize`) and the root height rule in
`indra/newview/llvoavatar.cpp` (`updateRootPositionAndRotation`, and the ground-sit part of `updateCharacter`).

```
Second Life Viewer Source Code
Copyright (C) 2010, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1 only.
```

The full text of the GNU Lesser General Public License version 2.1 is in `licenses/LGPL-2.1.txt`.

---

## Second Life viewer: when a jump or landing animation is over (Linden Research, Inc.)

`autoFinishStep` in `src/Viewer/AnimationState.hs` tells the server that our pre-jump or landing animation is
over, `ownAnimsStep` the same for every other animation of our avatar. The rule (which animations, when, and when
not) is the one of `requestStopMotion` and `onAnimStop` in `indra/newview/llagent.cpp` and of
`llmotioncontroller.cpp` and `llkeyframemotion.cpp` in `indra/llcharacter` of the Second Life viewer
(https://github.com/secondlife/viewer, commit 6ecec6386d172cf074d7b5ee7cf7ce41a4f3f7d7), written anew in Haskell.

```
llagent.cpp, llmotioncontroller.cpp, llkeyframemotion.cpp: Copyright (C) 2010, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1.
```

The full text of that license is in `licenses/LGPL-2.1.txt`.

---

## Second Life viewer: particle limit, Set Home Here (Linden Research, Inc.)

These parts follow rules of the Second Life viewer (https://github.com/secondlife/viewer), written anew:

- `engine/particle_system.h`, `engine/particle_wire_methods.inc` (in `sl-engine-dll.dll`), how many particles are drawn at once and
  what happens above that number: `indra/newview/llviewerpartsim.cpp`.
- `src/Viewer/SetHome.hs` (in `opengirl.exe`), what "Set Home Here" asks the region for: `indra/newview/llagent.cpp`,
  release 6.6.13.

```
llviewerpartsim.cpp, llagent.cpp: Copyright (C) 2010, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1.
```

The full text of that license is in `licenses/LGPL-2.1.txt`.

---

## Second Life viewer: smaller rules, and the names in our base libraries (Linden Research, Inc.)

These modules are our own code. Each follows a rule, a limit, a data layout or a formula of the Second Life viewer
(https://github.com/secondlife/viewer), and says so in a comment at the place; a few were read in the Firestorm viewer's copy of the
same file (https://github.com/FirestormViewer/phoenix-firestorm). In `opengirl.exe`, if nothing else is said:

| Our file | What it follows | Files of the Second Life viewer |
|----------|-----------------|---------------------------------|
| `src/Viewer/Maturity.hs` | the General / Moderate / Adult setting: how it is read, asked for and changed | `llstartup.cpp`, `llagentaccess.cpp`, `llagent.cpp`, `llviewerregion.cpp`, `indra_constants.h` |
| `src/Viewer/CofWriter.hs` | links in the Current Outfit folder: clothing order, folder links, what an outfit replaces, an item that is gone | `llappearancemgr.cpp`, `llviewerinventory.cpp`, `llaisapi.cpp` |
| `src/Viewer/OutfitStore.hs`, `src/Viewer/Inventory.hs` | order numbers in an outfit; when a folder is complete | `llappearancemgr.cpp`, `llinventorymodel.cpp` |
| `src/Viewer/Login.hs` | cleaning of the typed name and password; no second login attempt by itself | `lllineeditor.cpp`, `llpanellogin.cpp`, `llstartup.cpp`, `lllogininstance.cpp` |
| `src/Viewer/SeedRetry.hs` | when to stop asking a region for its addresses | `llviewerregion.cpp` |
| `src/Viewer/EventQueue.hs`, `src/Viewer/GUI/EventHandlers.hs`, `src/Viewer/GUI/MessageWiring.hs`, `src/Viewer/GUI/PanelState.hs` | chat and message details: blanks, typing, conferences, the busy answer, friends' rights | `llimview.cpp`, `llimprocessing.cpp`, `llfloaterimsession.cpp`, `llfloaterimnearbychat.cpp`, `llcallingcard.cpp`, `llagent.cpp` |
| `src/Audio/SoundFetchRetry.hs` | how a sound is asked for | `llviewerassetstorage.cpp` |
| `src/Viewer/MeshDecode.hs`, `src/Viewer/MeshCache.hs`, `src/Viewer/Mesh/HullSerialize.hs`, `src/Viewer/SceneFFI.hs`, `engine/mesh_decode.cpp` (in `sl-engine-dll.dll`) | mesh data: scale, normals, skin, level of detail, hulls | `llvolume.cpp`, `llface.cpp`, `llvoavatar.cpp`, `llvovolume.cpp`, `llmodel.cpp` |
| `src/Viewer/Skinning/PaletteEngine.hs` | which joint positions of a mesh count | `lljoint.cpp`, `llvoavatar.cpp` |
| `src/Viewer/Terrain.hs`, `src/Viewer/TextureEntry.hs` | layout of ground patches; packing of texture rotation | `llsurface.cpp`, `llsurfacepatch.cpp`, `llvlcomposition.cpp`, `llprimitive.cpp` |
| `engine/shaders/lighting.frag` | light on materials of the older kind | `softenLightF.glsl` |
| `src/Viewer/UdpCircuit.hs` | the number that says what a payment is: 5008 to an object, 5001 to a person | `lltransactiontypes.h` |

The modules in `src/LLAppearance`, `src/LLCharacter`, `src/LLCommon`, `src/LLCoreHttp`, `src/LLFilesystem`, `src/LLImage`,
`src/LLMessage`, `src/LLPrimitive`, `src/LLWindow` and `src/LLXml` are written anew in Haskell to stand in for the viewer's libraries of
the same names. They keep names, constants, flags and data layouts of its header files; most of them name the header in their first lines.

```
Second Life Viewer Source Code
All files named in the table, but for the ones below, and the same files in Firestorm's copy: Copyright (C) 2010, Linden Research, Inc.
softenLightF.glsl: Copyright (C) 2007, Linden Research, Inc.
llviewerregion.cpp: Copyright (C) 2010-2013, Linden Research, Inc.
llaisapi.cpp: Copyright (C) 2013, Linden Research, Inc.
llinventorymodel.cpp: Copyright (C) 2014, Linden Research, Inc.
llviewerinventory.cpp: Copyright (C) 2026, Linden Research, Inc.
llimprocessing.cpp: Copyright (C) 2018, Linden Research, Inc.
The header files behind the base libraries: Copyright (C) Linden Research, Inc., the year at the head of each one
Licensed under the GNU Lesser General Public License, version 2.1.
```

The full text of that license is in `licenses/LGPL-2.1.txt`.

---

## Second Life viewer: prim and sculpt shapes, spin, moving textures (Linden Research, Inc.)

These parts of `opengirl.exe` follow rules of the Second Life viewer (https://github.com/secondlife/viewer, commit
6ecec6386d172cf074d7b5ee7cf7ce41a4f3f7d7), written anew in Haskell:

- `src/Viewer/Volume.hs`, the shapes of prims (outlines, paths, cuts, holes, twists, tapers, texture places):
  `indra/llmath/llvolume.cpp` and `llvolume.h`; how many sides round prims have: also `indra/llmath/llvolumemgr.cpp`;
  the order of the turns in rings and balls: also `indra/llmath/llquaternion.cpp`.
- `src/Viewer/SculptCache.hs`, how a sculpt marked inside-out or mirrored is turned (`sculptTurn`):
  `indra/llmath/llvolume.cpp`.
- `src/Viewer/UdpCircuit.hs`, a sculpt of type 0 with a picture is drawn: `indra/llmath/llvolume.cpp`; which spins
  count (`omegaGate`): `indra/llmath/llquantize.h` and `indra/newview/llviewerobject.cpp`; a compressed update without
  a texture animation ends a running one: `indra/newview/llvovolume.cpp`; a grid of frames has at least one column and
  one row (`animSizeAtLeastOne`): `indra/llprimitive/lltextureanim.cpp`.

```
llvolume.cpp, llvolume.h, llvolumemgr.cpp, llquaternion.cpp, llquantize.h, lltextureanim.cpp, llviewerobject.cpp,
llvovolume.cpp:
Copyright (C) 2010, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1 only.
```

The full text of the GNU Lesser General Public License version 2.1 is in `licenses/LGPL-2.1.txt`.

---

## Second Life viewer: how strongly the sun lights things (Linden Research, Inc.)

`limitSunLight` in `src/Viewer/EEPParser.hs` holds the light of a sky's sun at the strength of a sun of 1: when the
largest of its three colour parts is above 1, all three are divided by it. The rule is the one of
`LLPipeline::setupHWLights` in `indra/newview/pipeline.cpp` of the Second Life viewer
(https://github.com/secondlife/viewer, commit ebae8725371ebb6a3a4f6ee213b7b038debb13fd), written anew in Haskell.

```
pipeline.cpp: Copyright (C) 2010, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1.
```

The full text of that license is in `licenses/LGPL-2.1.txt`.

---

## Second Life viewer: the ScratchPad of a compressed object update (Linden Research, Inc.)

`rewriteObjBlob` in `src/Viewer/NetCapPrivacy.hs` (the recording filter) finds the end of the
ScratchPad field. The rule (a size, then the data
with its own length in front, and the second number counts) is the one of `processUpdateMessage` in
`indra/newview/llviewerobject.cpp` and of `unpackBinaryData` in `indra/llmessage/lldatapacker.cpp` of the Second Life
viewer (https://github.com/secondlife/viewer, commit 6ecec6386d172cf074d7b5ee7cf7ce41a4f3f7d7), written anew in Haskell.

```
llviewerobject.cpp, lldatapacker.cpp: Copyright (C) 2010, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1.
```

The full text of that license is in `licenses/LGPL-2.1.txt`.

---

## GHC runtime system and Haskell libraries

`opengirl.exe` and `dj-broadcast-worker.exe` are written in Haskell and built with GHC 9.12.2, in its
native-bignum build (`int_native`), so they contain no GMP. They
contain the GHC runtime system and the Haskell library packages they use, linked in statically. All of
them are under permissive licences (BSD-3-Clause, BSD-2-Clause, MIT, ISC, and Zlib for `zlib-clib`).
In the Windows kit, `licenses/HASKELL-PACKAGES.txt` lists every package with its version and licence,
followed by each package's full licence text. It is generated from the build's own package plan when the
kit is made, so it always matches the programs in the kit. A source checkout does not contain that file:
there, the packages are the ones cabal resolves from `opengirlH.cabal` and `cabal.project`, and each
package's licence is in its own source package on Hackage (https://hackage.haskell.org/).

The GHC runtime system in `opengirl.exe` is **modified**: four of its files, `NonMovingMark.c`,
`Storage.c`, `NonMoving.c` and `Apply.cmm`, carry small fixes. The four patches and how to rebuild it are in
`integration/rts/` of the source repository; GHC's licence is in `licenses/GHC-LICENSE.txt`.

GHC: https://www.haskell.org/ghc/

---

## mpg123

This product uses **mpg123** (`libmpg123-0.dll`, version 1.32.10, unmodified) to decode MP3 audio.

```
Copyright (c) 1995-2020 by Michael Hipp and others,
free software under the terms of the LGPL v2.1
```

The full terms, including the complete text of the GNU Lesser General Public License version 2.1,
are in `licenses/mpg123-1.32.10-COPYING.txt` (the `COPYING` file of the mpg123 1.32.10 release,
unmodified). The list of authors is in the `AUTHORS` file of the same release.

The source tree also carries what the build needs to link against that DLL:

- `cbits/mpg123.h` and `cbits/fmt123.h`, the public headers of libmpg123. Their own notices read: "copyright 1995-2015 by the mpg123 project" (`mpg123.h`) and
  "copyright 1995-2020 by the mpg123 project" (`fmt123.h`), "free software under the terms of the LGPL
  2.1".
- `libs/libmpg123-0.def` and `libs/libmpg123.a`: the export list and the import library for
  `libmpg123-0.dll`. The import library holds only the stubs that call into the DLL, no mpg123 code.

These files are under the same LGPL 2.1 terms; the licence text is in `licenses/LGPL-2.1.txt` and in
`licenses/mpg123-1.32.10-COPYING.txt`.

mpg123: https://mpg123.org/

---

## LLVM libc++, libc++abi and libunwind

`libc++.dll` (libc++ with libc++abi) and `libunwind.dll` are part of the **LLVM Project** and are used
by the engine library as its C++ runtime. The LLVM Project is under the Apache License v2.0 with LLVM
Exceptions; the full text is in `licenses/LLVM-LICENSE.txt` (unmodified, as shipped with the LLVM
toolchain these DLLs come from).

LLVM: https://llvm.org/

---

## GCC runtime library (libgcc)

`libgcc_s_seh-1.dll` (needed by `openjp2.dll`) is part of the **GNU Compiler Collection**. It is
covered by the GNU General Public License version 3 or later with the GCC Runtime Library Exception
version 3.1. The full texts are in `licenses/GPL-3.0.txt` and
`licenses/GCC-RUNTIME-LIBRARY-EXCEPTION-3.1.txt` (unmodified, as shipped by MSYS2's `gcc-libs`
package).

GCC: https://gcc.gnu.org/

---

## mingw-w64 winpthreads

`libwinpthread-1.dll` is the POSIX threads library of the **mingw-w64** project:

```
Copyright (c) 2011 mingw-w64 project

Permission is hereby granted, free of charge, to any person obtaining a
copy of this software and associated documentation files (the "Software"),
to deal in the Software without restriction, including without limitation
the rights to use, copy, modify, merge, publish, distribute, sublicense,
and/or sell copies of the Software, and to permit persons to whom the
Software is furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
DEALINGS IN THE SOFTWARE.


/*
 * Parts of this library are derived by:
 *
 * Posix Threads library for Microsoft Windows
 *
 * Use at own risk, there is no implied warranty to this code.
 * It uses undocumented features of Microsoft Windows that can change
 * at any time in the future.
 *
 * (C) 2010 Lockless Inc.
 * All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without modification,
 * are permitted provided that the following conditions are met:
 *
 *
 *  * Redistributions of source code must retain the above copyright notice,
 *    this list of conditions and the following disclaimer.
 *  * Redistributions in binary form must reproduce the above copyright notice,
 *    this list of conditions and the following disclaimer in the documentation
 *    and/or other materials provided with the distribution.
 *  * Neither the name of Lockless Inc. nor the names of its contributors may be
 *    used to endorse or promote products derived from this software without
 *    specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AN
 * ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
 * WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
 * IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT,
 * INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
 * BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
 * DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
 * LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE
 * OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED
 * OF THE POSSIBILITY OF SUCH DAMAGE.
 */
```

mingw-w64: https://www.mingw-w64.org/

---

## mingw-w64 runtime

`opengirl.exe`, `dj-broadcast-worker.exe` and `sl-engine-dll.dll` are linked against the **mingw-w64** runtime (start-up code and C runtime support). Some
parts of that runtime are under licences that require their copyright and licence notices to be included
when it is distributed in binary form. Those notices, unmodified, are in
`licenses/mingw-w64-runtime-COPYING.txt` (the file `COPYING.MinGW-w64-runtime.txt` of the mingw-w64
toolchain that comes with GHC 9.12.2, unmodified). Its overall notice:

```
Copyright (c) 2009, 2010, 2011, 2012, 2013 by the mingw-w64 project
```

mingw-w64: https://www.mingw-w64.org/

---

## zlib

`opengirl.exe` and `dj-broadcast-worker.exe` contain **zlib** 1.3.2, the C library, linked in
statically through the Haskell package `zlib-clib`:

```
 (C) 1995-2026 Jean-loup Gailly and Mark Adler

  This software is provided 'as-is', without any express or implied
  warranty.  In no event will the authors be held liable for any damages
  arising from the use of this software.

  Permission is granted to anyone to use this software for any purpose,
  including commercial applications, and to alter it and redistribute it
  freely, subject to the following restrictions:

  1. The origin of this software must not be misrepresented; you must not
     claim that you wrote the original software. If you use this software
     in a product, an acknowledgment in the product documentation would be
     appreciated but is not required.
  2. Altered source versions must be plainly marked as such, and must not be
     misrepresented as being the original software.
  3. This notice may not be removed or altered from any source distribution.

  Jean-loup Gailly        Mark Adler
  jloup@gzip.org          madler@alumni.caltech.edu
```

zlib: https://zlib.net/

---

## libffi

`opengirl.exe` and `dj-broadcast-worker.exe` contain **libffi** 3.3, which the GHC runtime system uses
for foreign calls, linked in statically:

```
libffi - Copyright (c) 1996-2019  Anthony Green, Red Hat, Inc and others.
See source files for details.

Permission is hereby granted, free of charge, to any person obtaining
a copy of this software and associated documentation files (the
``Software''), to deal in the Software without restriction, including
without limitation the rights to use, copy, modify, merge, publish,
distribute, sublicense, and/or sell copies of the Software, and to
permit persons to whom the Software is furnished to do so, subject to
the following conditions:

The above copyright notice and this permission notice shall be
included in all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED ``AS IS'', WITHOUT WARRANTY OF ANY KIND,
EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY
CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE
SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
```

libffi: https://sourceware.org/libffi/

---

## OpenJPEG

This product uses **OpenJPEG**, an open-source JPEG-2000 codec, for JPEG-2000 decoding. The kit ships
OpenJPEG 2.5.3 (`openjp2.dll`).

The source tree also carries `engine/build_baseline/Release/libopenjp2.a`, the import library the
engine links against for `openjp2.dll`. It holds only the stubs that call into the DLL, no OpenJPEG code.

OpenJPEG is distributed under the **2-clause BSD license**. The `LICENSE` file of OpenJPEG 2.5.3:

```
/*
 * The copyright in this software is being made available under the 2-clauses 
 * BSD License, included below. This software may be subject to other third 
 * party and contributor rights, including patent rights, and no such rights
 * are granted under this license.
 *
 * Copyright (c) 2002-2014, Universite catholique de Louvain (UCL), Belgium
 * Copyright (c) 2002-2014, Professor Benoit Macq
 * Copyright (c) 2003-2014, Antonin Descampe
 * Copyright (c) 2003-2009, Francois-Olivier Devaux
 * Copyright (c) 2005, Herve Drolon, FreeImage Team
 * Copyright (c) 2002-2003, Yannick Verschueren
 * Copyright (c) 2001-2003, David Janssens
 * Copyright (c) 2011-2012, Centre National d'Etudes Spatiales (CNES), France 
 * Copyright (c) 2012, CS Systemes d'Information, France
 *
 * All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS `AS IS'
 * AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 * ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE
 * LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 * CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 * SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 * INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 * CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 * ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
 * POSSIBILITY OF SUCH DAMAGE.
 */
```

Earlier editions of this notice also named, and still name: Copyright (c) 2010-2011, Kaori Hagihara;
Copyright (c) 2008-2013, Jaroslav Kralovec.

OpenJPEG: https://www.openjpeg.org/

---

## Dear ImGui

The engine library `sl-engine-dll.dll` draws the user interface with **Dear ImGui** 1.92.7 WIP (the
docking branch), with local changes listed in `engine/vendor/imgui/OPENGIRL_PATCHES.md`.

```
Copyright (c) 2014-2026 Omar Cornut
```

Dear ImGui is under the MIT License. The full text is in `licenses/ImGui-LICENSE.txt` (the upstream
`LICENSE.txt` of the vendored version, unmodified).

Dear ImGui: https://github.com/ocornut/imgui

---

## stb

This product uses these single-file libraries by Sean Barrett (https://github.com/nothings/stb):

- **stb_vorbis** v1.25 of 2026-12-08, with small local changes (`cbits/stb_vorbis.c`), to decode Ogg Vorbis sound assets in `opengirl.exe`;
- **stb_image** v2.30, to decode images in the engine library, and World Map tiles in `opengirl.exe`
  (`cbits/map_tile_jpeg.c`), with two lines changed for the engine library (they are marked "OpenGirl" in
  `engine/vendor/stb/stb_image.h`);
- **stb_truetype** v1.26, **stb_rect_pack** v1.01 and **stb_textedit** v1.14, in the slightly modified
  copies that Dear ImGui ships (`imstb_truetype.h`, `imstb_rectpack.h`, `imstb_textedit.h`), for fonts
  and text entry in the engine library.

Each is dual-licensed, public domain (Unlicense) or MIT; this product uses them under the MIT
alternative:

```
Copyright (c) 2017 Sean Barrett
Permission is hereby granted, free of charge, to any person obtaining a copy of
this software and associated documentation files (the "Software"), to deal in
the Software without restriction, including without limitation the rights to
use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies
of the Software, and to permit persons to whom the Software is furnished to do
so, subject to the following conditions:
The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.
THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
```

stb: https://github.com/nothings/stb

---

## RenderDoc in-application API header

The engine library includes `engine/renderdoc_app.h`, the header of the RenderDoc in-application API,
so that a developer can capture frames when the viewer runs under the RenderDoc graphics debugger:

```
The MIT License (MIT)

Copyright (c) 2015-2026 Baldur Karlsson

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
THE SOFTWARE.
```

RenderDoc: https://renderdoc.org/

---

## cgltf

The engine library includes cgltf 1.15 (`engine/vendor/cgltf/cgltf.h`), a single-file glTF 2.0 parser
used by the engine's glTF loader. Its notice, from the end of that file:

```
cgltf is distributed under MIT license:

Copyright (c) 2018-2021 Johannes Kuhlmann

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
```

cgltf: https://github.com/jkuhlmann/cgltf

cgltf carries a copy of the jsmn JSON tokenizer inside the same file (marked "Source:
https://github.com/zserge/jsmn, License: MIT"). jsmn's licence:

```
Copyright (c) 2010 Serge A. Zaitsev

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
THE SOFTWARE.
```

---

## FreeType

The engine library draws colour emoji with **FreeType** 2.15.0, under the FreeType License (FTL):

```
Portions of this software are copyright © 2026 The FreeType Project
(https://freetype.org).  All rights reserved.
```

This software is based in part on the work of the FreeType Team. The full licence is in
`licenses/FreeType-FTL.txt` (`docs/FTL.TXT` of the FreeType 2.15.0 release, unmodified). The viewer's
About panel shows the same credit.

FreeType: https://freetype.org/

---

## Inter font

The user interface text is set in **Inter** (`fonts/Inter.ttf`, Inter Variable, font version 4.001,
unmodified):

```
Copyright (c) 2016 The Inter Project Authors (https://github.com/rsms/inter)
```

Inter is licensed under the SIL Open Font License, Version 1.1. The licence, with that copyright notice,
is in `licenses/OFL-1.1.txt` (the `LICENSE.txt` of the Inter 4.1 release, unmodified).

Inter: https://rsms.me/inter/

---

## miniaudio

Audio playback uses **miniaudio** v0.11.25 by David Reid (`cbits/miniaudio.h`), which is public domain
or MIT-0 (no notice is required; we credit it with thanks).

miniaudio: https://miniaud.io/

---

## crypton C code

`opengirl.exe` uses the Haskell package **crypton** 1.1.3, whose own licence (BSD-3-Clause) is in the
Windows kit's `licenses/HASKELL-PACKAGES.txt` and in the crypton package on Hackage. crypton carries C code from several upstream projects, each under the
terms stated in its own files:

| Part | Files in crypton | Copyright | Licence |
|------|------------------|-----------|---------|
| crypton's own C code (hashes, ciphers, AES, key derivation) | `cbits/crypton_*.c`, `cbits/aes/` | Vincent Hanquez 2006-2015; Olivier Chéron 2020; Brandon Hamilton 2016; Thomas DuBuisson | BSD-2-Clause or BSD-3-Clause, per file |
| fast-pbkdf2 | `cbits/crypton_pbkdf2.c` | written 2015 by Joseph Birr-Pixton, ported 2017 by Nicolas Di Prima | CC0-1.0 |
| P-256 | `cbits/p256/` | 2013 The Android Open Source Project | BSD-3-Clause |
| curve25519-donna | `cbits/curve25519/` | 2008 Google Inc. (Adam Langley; derived from public-domain code by Daniel J. Bernstein) | BSD-3-Clause |
| ed25519-donna | `cbits/ed25519/` | Andrew M. | public domain |
| BLAKE2 | `cbits/blake2/` | 2012 Samuel Neves | CC0-1.0, OpenSSL or Apache-2.0; used under CC0-1.0 |
| Argon2 | `cbits/argon2/` | 2015 Daniel Dinu, Dmitry Khovratovich, Jean-Philippe Aumasson, Samuel Neves | CC0-1.0 or Apache-2.0; used under CC0-1.0 |
| Ed448-Goldilocks (decaf) | `cbits/decaf/` | 2014-2017 Cryptography Research, Inc. | MIT |

The CC0-1.0 dedication is at https://creativecommons.org/publicdomain/zero/1.0/ .

crypton's own C code (the BSD-2-Clause form; the files under BSD-3-Clause add the clause in crypton's
licence):

```
Copyright (C) 2006-2009 Vincent Hanquez <vincent@snarc.org>

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:
1. Redistributions of source code must retain the above copyright
   notice, this list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright
   notice, this list of conditions and the following disclaimer in the
   documentation and/or other materials provided with the distribution.

THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS OR
IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
```

P-256:

```
Copyright 2013 The Android Open Source Project

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:
    * Redistributions of source code must retain the above copyright
      notice, this list of conditions and the following disclaimer.
    * Redistributions in binary form must reproduce the above copyright
      notice, this list of conditions and the following disclaimer in the
      documentation and/or other materials provided with the distribution.
    * Neither the name of Google Inc. nor the names of its contributors may
      be used to endorse or promote products derived from this software
      without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY Google Inc. ``AS IS'' AND ANY EXPRESS OR
IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF
MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO
EVENT SHALL Google Inc. BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO,
PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS;
OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY,
WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR
OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF
ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
```

curve25519-donna:

```
Copyright 2008, Google Inc.
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are
met:

    * Redistributions of source code must retain the above copyright
notice, this list of conditions and the following disclaimer.
    * Redistributions in binary form must reproduce the above
copyright notice, this list of conditions and the following disclaimer
in the documentation and/or other materials provided with the
distribution.
    * Neither the name of Google Inc. nor the names of its
contributors may be used to endorse or promote products derived from
this software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
"AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
```

Ed448-Goldilocks (the upstream project's `LICENSE.txt`; crypton's copy carries the per-file notice
"Released under the MIT License"):

```
The MIT License (MIT)

Copyright (c) 2014-2017 Cryptography Research, Inc.

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
THE SOFTWARE.
```

crypton: https://github.com/kazu-yamamoto/crypton

---

## xxHash

The Haskell package **hashable** 1.5.1.0, linked into `opengirl.exe`, bundles the header-only
**xxHash** 0.8.3 (`xxHash-0.8.3/xxhash.h`):

```
Copyright (C) 2012-2023 Yann Collet

BSD 2-Clause License (https://www.opensource.org/licenses/bsd-license.php)

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are
met:

   * Redistributions of source code must retain the above copyright
     notice, this list of conditions and the following disclaimer.
   * Redistributions in binary form must reproduce the above
     copyright notice, this list of conditions and the following disclaimer
     in the documentation and/or other materials provided with the
     distribution.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
"AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
```

xxHash: https://github.com/Cyan4973/xxHash

---

## Dear ImGui built-in fonts

Dear ImGui compiles two fonts into `sl-engine-dll.dll` as data (`imgui_draw.cpp`): **ProggyClean**
and a minimal build of **ProggyForever**. Each is under the MIT License; the texts below are each
project's own `LICENSE` file.

ProggyClean (https://github.com/bluescan/proggyfonts):

```
MIT License

Copyright (c) 2004, 2005 Tristan Grimmer

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
```

ProggyForever (https://github.com/ocornut/proggyforever):

```
The MIT License (MIT)

Copyright (c) 2026 Disco Hello
Copyright (c) 2019,2023 Tristan Grimmer

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
```

---

## Vulkan headers

`sl-engine-dll.dll` is compiled against the Vulkan API headers from the Vulkan SDK (headers only; the
Vulkan loader `vulkan-1.dll` comes with the graphics driver and is not shipped).

```
Copyright 2015-2026 The Khronos Group Inc.
SPDX-License-Identifier: Apache-2.0
```

The full Apache License 2.0 text is in `licenses/Apache-2.0.txt`.

Vulkan-Headers: https://github.com/KhronosGroup/Vulkan-Headers

---

## AMD FidelityFX Super Resolution 1.0: RCAS

The sharpening pass `engine/shaders/fsr_rcas.frag` is based on the RCAS (Robust Contrast-Adaptive
Sharpening) algorithm of **AMD FidelityFX Super Resolution 1.0**.

```
Copyright (c) 2021 Advanced Micro Devices, Inc. All rights reserved.
```

It is used under the MIT licence; the full text, with the notice above, is in
`licenses/MIT-AMD-FidelityFX-FSR.txt` (the `license.txt` of the FidelityFX-FSR repository, unmodified).

FidelityFX FSR: https://github.com/GPUOpen-Effects/FidelityFX-FSR

---

## Khronos PBR Neutral tone mapper

The function `PBRNeutralToneMapping` in `engine/shaders/composite.frag` is the **Khronos PBR Neutral**
tone mapper, adapted from the glTF Sample Viewer of The Khronos Group Inc., which is under the Apache
License 2.0. The full licence text is in `licenses/Apache-2.0.txt`.

glTF Sample Viewer: https://github.com/KhronosGroup/glTF-Sample-Viewer

---

## ACES filmic tone curve fit

The function `ACESFilm` in `engine/shaders/composite.frag` uses the curve fit to the ACES filmic tone
mapping curve published by **Krzysztof Narkowicz** in 2016 ("ACES Filmic Tone Mapping Curve",
https://knarkowicz.wordpress.com/2016/01/06/aces-filmic-tone-mapping-curve/). The author offers it as
public domain (CC0) or under the MIT licence; no notice is required, and we credit it with thanks.

---

## Second Life viewer: layers of the wave picture (Linden Research, Inc.)

`engine/shaders/water_own_waves.glsl` draws the wave picture a region brings with it. The sizes, speeds and
weights of its three layers, and the bend that keeps the repeats from lining up, are taken from the Second
Life viewer's water shaders (`class1/environment/waterV.glsl` and `class3/environment/waterF.glsl`,
https://github.com/secondlife/viewer, commit ebae8725371e), so the picture looks the way its creator saw it.
The function `mirrorLL` in `engine/shaders/water_high.glsl` takes from the same `waterF.glsl` what the region's two
Fresnel settings do to the mirror.

```
Copyright (C) 2005-2023, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1.
```

`water_own_waves.glsl` and that function are under the same licence; the full text is in `licenses/LGPL-2.1.txt`.

---

## minimp3 (in the source tree only)

`cbits/minimp3.h` is **minimp3** by lieff (https://github.com/lieff/minimp3), dedicated to the public
domain under CC0 1.0 (https://creativecommons.org/publicdomain/zero/1.0/). It is in the source tree from
an earlier version of the audio code and is not compiled into the programs.

---

## References: shaders written from published methods

These shaders were written from the published descriptions of the methods below, not from other
implementations' code:

- `engine/shaders/fxaa.frag`: Timothy Lottes, *FXAA*, NVIDIA white paper, 2009.
- `engine/shaders/brdf_lut.frag`, `engine/shaders/prefilter_env.frag`: the split-sum approximation from
  Brian Karis, *Real Shading in Unreal Engine 4*, SIGGRAPH 2013 course "Physically Based Shading in
  Theory and Practice"; the GGX distribution from Bruce Walter, Stephen R. Marschner, Hongsong Li and
  Kenneth E. Torrance, *Microfacet Models for Refraction through Rough Surfaces*, EGSR 2007, with
  standard GGX importance sampling.
- `engine/shaders/irradiance_convolve.frag`: the standard cosine-weighted irradiance convolution of an
  environment map.
- `engine/shaders/equirect_to_cube.frag`: the standard equirectangular-to-cube-map projection.

---

## References: rules looked up in the Second Life Viewer (Linden Research, Inc.)

The mesh uploader (`src/Viewer/Upload/`) writes files that Linden Lab's viewer and servers have to accept, and it tells
creators what others will see. Where no public documentation says how, we read the source of the Second Life Viewer:
https://github.com/secondlife/viewer, version 26.5.2, commit 22c7d0383adaff64920bd10ee351b6afb287ffa0. Our code was
written anew in Haskell, and no text was copied, but it follows the same rules, so that it comes to the same answers.
A comment in our code that names one of these files means the lines of that commit:

| File of the Second Life Viewer | What we looked up |
|--------------------------------|-------------------|
| `indra/llprimitive/llmodel.cpp` | how a mesh asset, its physics shape and its skin are written and read; when a triangle is too flat |
| `indra/llmath/llvolume.cpp`, `llvolume.h` | what a reader of mesh assets refuses or repairs; 8 faces for one asset |
| `indra/llcommon/llsdserialize.h` | that a mesh asset has no line in front that names its format |
| `indra/llcharacter/lljoint.h` | the number of bones a mesh may use |
| `indra/newview/llmeshrepository.cpp`, `llviewerobject.h` | the estimate of the download weight; which level is shown when one is missing; the names of the physics shapes |
| `indra/newview/llmodelpreview.cpp`, `gltf/llgltfloader.cpp` | the endings of names (`_LOD0`, `_PHYS`); names of materials; when a physics shape is refused |
| `indra/newview/llvovolume.cpp`, `llvoavatar.cpp`, `llviewercontrol.cpp`, `app_settings/settings.xml`, `indra/llmath/llvolumemgr.cpp` | how far away each level of detail is seen |
| `indra/newview/skins/default/xui/en/strings.xml` | which blocks the server insists on |

```
Second Life Viewer Source Code: Copyright (C) 2010-2014, 2020, 2022, Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1 only.
```

The full text of the licence is in `licenses/LGPL-2.1.txt`.

---

## Acknowledgements

**Second Life protocol.** OpenGirl's network code follows the Second Life message protocol. Where the
public documentation of a message layout or field format is incomplete, we used the **OpenMetaverse**
library (BSD licence) and its continuation **libremetaverse** as a protocol reference, for example for
the legacy 86-byte particle system block (`src/LLMessage/PackedParticle86.hs`) and for the terse object
update and collision plane layouts (`src/Viewer/UdpCircuit.hs`). We thank both projects.

- libopenmetaverse: https://github.com/openmetaversefoundation/libopenmetaverse
- libremetaverse: https://github.com/cinderblocks/libremetaverse

**Second Life Viewer (Linden Research, Inc., LGPL 2.1).** We read its source for behaviour the message template does not
describe, and wrote our own code: the account block list's exchange and file format (`src/Viewer/AccountBlockList.hs`,
after `newview/llmutelist.cpp` and `llmessage/llxfermanager.cpp`, commit 6ecec638), and when messages sent while
the account was offline are asked for and which of them still count (`src/Viewer/OfflineMessages.hs`, after
`newview/llimprocessing.cpp`). https://github.com/secondlife/viewer

**Artwork.**

- Teleport-screen pictures (`assets/tp/`): generated with Google's Gemini image model
  (gemini-2.5-flash-image) in November 2026 from the project's own character sheets, then selected and
  retouched by the project; directed by Yeuph. These are AI-generated images. Licensed under CC BY 4.0
  (https://creativecommons.org/licenses/by/4.0/legalcode).
- `assets/ui_pick/wood_table_001_diff_1k.jpg`: "Wood Table 001" from Poly Haven, photographed by
  Dimitrios Savva, processed by Rico Cilliers; CC0 (https://polyhaven.com/a/wood_table_001). Details in
  `assets/ui_pick/SOURCE.txt`.
- `assets/moon.png`: a photograph taken by the project. Licensed under CC BY 4.0
  (https://creativecommons.org/licenses/by/4.0/legalcode).
- The OpenGirl logo (`assets/opengirl_logo.png`) and the app icon made from it (`assets/icon/`): the
  logo was made with ChatGPT and Gemini, directed by Yeuph; its "OpenGirl" lettering is a Gemini
  (gemini-3-pro-image) edit of the original, composited into it by the project. The app icon is a crop
  of the logo (her face). Licensed under CC BY 4.0
  (https://creativecommons.org/licenses/by/4.0/legalcode).
- The persona pictures (`suite/art/persona_goth.jpg`, `suite/art/persona_cottage.jpg`,
  `suite/art/persona_pastel.jpg`): made with Google generative AI (Gemini), directed by Yeuph. Licensed
  under CC BY 4.0 (https://creativecommons.org/licenses/by/4.0/legalcode).
- The persona sheets (`suite/art/personas/`): made with ChatGPT (OpenAI), directed by Yeuph. These are
  AI-generated images. Licensed under CC BY 4.0 (https://creativecommons.org/licenses/by/4.0/legalcode).

---

## Test data: the Second Life message template (Linden Research, Inc.; shipped in this source tree as test data)

`tools/recfilter_gate/data/message_template.msg` is Linden Lab's public UDP message template, copied
unchanged from https://github.com/secondlife/viewer (`scripts/messages/message_template.msg`, commit
6ecec6386d172cf074d7b5ee7cf7ce41a4f3f7d7). It is
used only by tests (`test/Gate/Main.hs`, `test/LeanSlwire/Main.hs`) and is in no OpenGirl program.

```
message_template.msg: Copyright Linden Research, Inc.
Licensed under the GNU Lesser General Public License, version 2.1.
```
