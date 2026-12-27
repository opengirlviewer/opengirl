# OpenGirl architecture

This page is for someone who has never seen this code base. It explains how the
pieces fit together, which thread owns what, and where to start for the most common
kinds of change. It ends with a one-line map of every Haskell module under `src/`.

Function and file names are given so you can search for them; line numbers are left
out because they move. If this page and the code disagree, the code wins — please fix
the page in the same change.

## The two halves

OpenGirl is a Second Life viewer in two parts:

* **The viewer** — Haskell. The executable is built from `app/OpenGirl.hs` (the
  `opengirl` target in `opengirlH.cabal`) on top of a library made of everything in
  `src/`. It logs in, speaks the Second Life UDP and HTTP protocols, keeps the
  viewer's state, decides what to draw, and describes the user interface.
* **The engine** — C++ and Vulkan, in `engine/`, built separately into a DLL
  (`sl-engine-dll`, see `engine/CMakeLists.txt` and `build_engine.sh`). It owns the
  GPU, the render graph, the ImGui overlay and the authoritative scene store. The
  viewer talks to it only through a C API (`engine/renderer_c_api.h`), imported on
  the Haskell side in `Renderer.FFI`, `Viewer.SceneFFI`, `Viewer.UIFFI` and other
  `*FFI` modules.

Audio runs in a **separate process** started by the viewer (`opengirl.exe --audio-worker`,
client in `Audio.WorkerClient`); if it dies the viewer carries on. Texture and mesh
download/decode run inside the viewer process (`Viewer.TextureCache`, `Viewer.MeshCache`).
`texture-worker.exe` and `mesh-worker.exe` (clients `Texture.WorkerClient`,
`Mesh.WorkerClient`) still build, but nothing in the viewer starts them today.

## Data flow: from login to pixels and back

1. **Login.** When the viewer is started without a login choice, `main` in
   `app/OpenGirl.hs` runs a short-lived login menu (`Viewer.PreSession`) that only
   collects the choice and then starts the viewer again. The normal start calls
   `Viewer.Login.login`, which sends the XML-RPC login request (`loginRequest`, encoded
   with `LLXml.XMLRPC`). A successful reply carries the simulator address, the circuit
   code, the session ids and the *seed capability* URL.
2. **Capabilities.** `Viewer.Capabilities.requestCapabilities` posts the list of
   wanted capability names to the seed capability and gets back one URL per name
   (for example the event queue).
3. **UDP circuit.** The viewer starts a receive thread that runs
   `Viewer.UdpCircuit.runReceiveLoop`, wrapped in `receiveLoopLastResort` so a loop
   that dies marks the circuit dead instead of failing silently. Each packet goes
   through `handlePacket` to `dispatchMessage`, which switches on the message
   number — for example `12 -> handleObjectUpdate` and `139 -> handleChatFromSimulator`.
4. **Event queue.** HTTP-only messages arrive on the EventQueueGet long poll:
   `Viewer.EventQueueManager` forks `Viewer.EventQueue.runEventQueue`, whose
   `dispatchEvents` hands each event to the matching handler.
5. **Handlers update state**, in two directions:
   * **Scene data** (objects and avatars): handlers enqueue parsed objects into
     a `Viewer.SceneBuffer`. A dedicated consumer thread drains it and calls
     `Viewer.SceneFFI.sceneInsert`, which writes into the engine's
     `SceneObjectManager` through the C export `scene_insert`. That C++ store — not a
     Haskell map — is the authoritative scene.
   * **Everything else** (chat, IMs, friends, inventory, ...): `Viewer.UdpCircuit`
     holds callback slots such as `ucOnChat`. At startup
     `Viewer.CallbackWiring.wireCallbacks` fills them in; many of them call functions
     in `Viewer.GUI.MessageWiring` (for chat, `wireChat`) that update the shared GUI
     state record `GUIState` in `Viewer.GUI.PanelState`.
6. **Frame build.** The render thread runs `frameLoop` in `app/OpenGirl.hs`. Each
   frame it resolves object transforms (`Viewer.SceneResolve`, which calls the engine's
   `scene_resolve_transforms`) and builds the draw lists in
   `Viewer.Frame.DrawLoopBody.runDrawLoopBody`.
7. **UI as data.** `Viewer.Frame.PanelSubmit` calls `Viewer.GUI.Panels.renderAllPanels`,
   which returns a plain list of `UICmd` values (`Viewer.UITypes`) describing every open
   panel. There is no retained widget state on the Haskell side.
8. **Across the C FFI.** `Viewer.UIFFI` (`submitUIResubmit`, or `submitUI`) marshals
   that list and calls the C function `renderer_submit_ui`
   (`engine/renderer_c_api.cpp`), which draws it with ImGui inside the engine.
9. **Engine draws.** Inside the engine, `VulkanEngine::endFrameBody`
   (`engine/vk_engine.cpp`) resets the render graph, adds the passes (shadow,
   G-buffer, lighting, forward, bloom, composite, ...), compiles it and records it.
10. **Events back.** `renderer_submit_ui` returns what the user did this frame as raw
    event structs; `Viewer.UITypes.rawToEvent` turns them into `UIEvent` values (button clicks,
    text changes, menu items, ...). `Viewer.Frame.UIEventDispatch` passes them to
    `Viewer.GUI.EventHandlers.handleUIEvents`, which turns them into actions — for
    example `vaSendChat` sends a chat message — and the loop starts again.

## Threading model

There are three kinds of thread. The rules below are not style preferences: breaking
them has caused crashes. The ground truth is the PIN taxonomy and the do-not-break rules in
`CLAUDE.md` (a public checkout's `CLAUDE.md` imports `AGENTS.md`: sections 8 and 9); this
section is a plain-words summary of them.

### The render thread (`hs-render`)

The thread that runs `main` initialises the engine (`rendererInit`) and then stays the
render thread for the whole session; it registers itself with the engine under the
name `hs-render` and runs `frameLoop`. Only this thread may:

* create or free GPU buffers and textures, including avatar bone-palette buffers;
* drain the deferred-destroy and palette-invalidation queues;
* talk to Vulkan (record, submit, present) and run ImGui (`renderer_submit_ui`);
* resolve the scene from Haskell `SceneObject` values (see the rule on lazy values below);
* poke the crash-phase markers used by crash diagnostics.

### Network threads

* the **UDP receive thread** (`runReceiveLoop`);
* the **event-queue thread(s)** (`runEventQueue`);
* the **scene consumer thread** that drains `Viewer.SceneBuffer` into the engine's
  scene store (the store takes an exclusive lock for writes).

Network threads parse messages and update state, but they never free GPU resources.
When a message means "this avatar's palette is stale", the handler only appends the
avatar's id to a queue (`paletteInvalidQueueRef`); the render thread drains that queue
and frees the old buffers itself. Freeing from the network thread caused
use-after-free crashes.

### Fetch lanes and workers

* in-process download workers (for example the texture fetch workers started in
  `Viewer.TextureCache`);
* the out-of-process texture, mesh and audio workers described above;
* a few dedicated Haskell workers, such as the scene resolve worker in
  `Viewer.SceneDoubleBuffer`;
* two threads behind the window "Upload a model" while it is open (`Viewer.Upload.Look`):
  one reads the model file, the other draws pictures of it. Each texture is read in a short
  thread of its own, so that it can be stopped;
* thread pools inside the engine, all sized from one rule (`pool_sizing()` in
  `engine/job_system.cpp`, mirrored in `Viewer.PoolSizing`).

### The rule about lazy values

Haskell values are evaluated lazily. If two threads force the same unevaluated value
at the same time, the GHC runtime can crash. So a piece of Haskell code may run off the
render thread only if it is the *only* thread that forces the values it touches — the
"sole forcer" of that data — or if it works on plain data that is already fully
evaluated. This is why scene resolution over `SceneObject` values is not split across
threads with `forkIO`, and why the one off-thread resolve worker only reads fully
evaluated, isolated data. C++ work over plain structs copied out on the render thread
is not affected by this rule.

`CLAUDE.md` gives every piece of per-frame work one of five classes:

| class | meaning in plain words |
|---|---|
| `PIN_RENDER` | must run on `hs-render` (GPU frees, buffer create/destroy, ImGui, crash pokes) |
| `PIN_ENGINE` | Vulkan record/submit/present inside the engine |
| `PIN_SOLE_FORCER(domain)` | Haskell work that may run elsewhere because it is the only thread forcing that data |
| `PIN_SEQ(chain)` | work whose order matters; reordering it gives wrong output or crashes |
| `FREE` | plain data in, plain data out; any thread |

New per-frame code must say which class it is in.

### Other hard rules that touch threads

* The viewer executable runs with GHC's non-moving garbage collector (the `-xn` RTS
  flag in its `-with-rtsopts`). Do not remove it.
* The synchronous image-pool drain on teleport (`Renderer_TextureClearAll`) and the
  lock order inside the engine's texture manager are deliberate; read the warnings in
  `CLAUDE.md` before touching either.

## Where to start

### Add or change a panel

1. Write a render function `GUIState -> IO [UICmd]` — in `Viewer.GUI.Panels` next to
   `renderFriends`, or in a new module under `src/Viewer/GUI/`.
2. Give the panel a name and window id in `Viewer.GUI.PanelSpec` (the list of named
   panels; see the `"Friends"` entry).
3. Add one line to the list in `renderAllPanels`, following the pattern
   `if isOpen "Friends" then dock "Friends" (renderFriends gs) else pure []`.
4. Keep the panel's state as `IORef`s in `GUIState` (`Viewer.GUI.PanelState`), take
   widget ids from the bands in `Viewer.GUI.WidgetIds`, and handle its events in
   `Viewer.GUI.EventHandlers.handleUIEvents` (or the panel's own handler).
5. A new module must be listed in `opengirlH.cabal`, and exported functions need
   `{-# INLINE #-}` pragmas (a `CLAUDE.md` rule).

### Add a handler for a protocol message

1. UDP: add a case to `dispatchMessage` in `Viewer.UdpCircuit` that calls your
   `handleXxx cfg payload`. Message names and numbers come from the public Second
   Life message template. HTTP event-queue messages go through
   `Viewer.EventQueue.dispatchEvents` instead.
2. Parse in the handler. If the GUI needs the result, add a callback slot to
   `UdpConfig` (like `ucOnChat`), fill it in `Viewer.CallbackWiring.wireCallbacks`,
   and put the GUI update in `Viewer.GUI.MessageWiring`.
3. The handler runs on a network thread: never free GPU resources there; queue the
   work for the render thread.

### Add a property test

1. Write a `prop_...` function in the `Properties` module of the library you changed
   (`src/LLCommon/Properties.hs`, `src/Viewer/Properties.hs`, ...).
2. Add it to that module's list — for viewer code, a `qc "name" prop` entry in
   `viewerProperties`.
3. The runner is `test/Main.hs`, the `properties` test-suite in `opengirlH.cabal`. The
   full local gate is `tools\qc_local.ps1` (see `CONTRIBUTING.md`).
4. Larger checks are standalone `*-selftest` executables in `opengirlH.cabal`; a selftest
   that must run on every build is listed in `tools/selftest_registry.txt`.

### Add a button to the Suite

The OpenSuite window is drawn by the viewer from a data file:

1. Add a row to a section of `suite/suite_menu.json`: `id`, `label`, `line`,
   `state`, optional `gates`, and an `action` with a `script` (relative to `suite/`),
   `args` and `console`.
2. `Viewer.Suite.Run` reads the file and `Viewer.Suite.Menu` parses it, `Viewer.Suite.Render`
   draws it (pure, state to `[UICmd]`), and `Viewer.Suite.Run` starts the script with
   `powershell.exe` in the Suite folder.
3. A gate name is a flag written by `Write-Gates` in `suite/start.ps1` (for example
   `claude_on_path`); add yours there if the button needs one.
4. Put the script itself in `suite/tools/`.

### Add an engine render pass

1. In `VulkanEngine::endFrameBody` (`engine/vk_engine.cpp`), between
   `_renderGraph.reset()` and `_renderGraph.compile()`, add
   `_renderGraph.addPass("name")` with its `.read(...)` and `.write(...)` resources and
   a `.setExecute(...)` callback. The existing `gbuffer` and `lighting` passes are good
   models; the builder is declared in `engine/render_graph.h`.
2. Put new shaders in `engine/shaders/` and add them to `SHADER_SOURCES` in
   `engine/CMakeLists.txt` (compiled with `glslc`).
3. Build the engine with `build_engine.sh`. Engine C++ stays in `engine/`; do not
   put C++ in `src/` or `app/`.
4. If the viewer must call something new, add a C export to `engine/renderer_c_api.h`
   and a `foreign import` in `Renderer.FFI`. A viewer built against an older engine
   import library cannot link a new export, so prefer extending existing structs.

## Module map

One line per module, grouped by folder. The summaries are written from each module's
header comment.

### `src/`

- `FSDir` — Path resolution and manipulation for the filesystem library (cache, settings and skin folders).
- `FSDirIterator` — Glob-based directory iteration.
- `FSDiskCache` — UUID-keyed disk cache with size-limited purging.
- `FSFFI` — C-callable exports for the filesystem library.
- `FSProperties` — QuickCheck properties for the filesystem library.
- `FSTypes` — Shared types for the filesystem library (path kinds, asset types, file modes).
- `FSVFS` — Asset read/write by UUID and asset type over cache files.
- `OracleCompare` — Checks the Haskell transform model against recorded reference transform data.
- `Properties` — QuickCheck properties for the SL-to-Vulkan transform pipeline.
- `QCReplay` — Runs one QuickCheck property and, on failure, prints a line that replays the exact seed.
- `TransformFFI` — FFI bridge for the verified Haskell transform pipeline.
- `TransformModel` — Haskell verification model for the SL -> Vulkan transform pipeline.

### `src/Audio/`

- `Audio.AttachedSoundQueue` — One-shot object sounds handed from the UDP thread to the frame's sound pass.
- `Audio.Engine` — Miniaudio FFI bindings with teleport-safe lifecycle.
- `Audio.Icy` — Shoutcast/Icecast in-band metadata ("ICY").
- `Audio.LoopSoundIndex` — Which scene objects carry a looped sound right now, so the sound pass looks them up instead of scanning the scene.
- `Audio.SoundCache` — Download, cache, and play SL sound assets.
- `Audio.Stream` — Streaming audio playback for Shoutcast/Icecast MP3 streams.
- `Audio.WorkerClient` — Viewer-side interface to the audio worker process.
- `Audio.WorkerMain` — Out-of-process audio worker; owns the audio engine and all audio FFI calls.

### `src/Audio/Broadcast/`

- `Audio.Broadcast.Admin` — Public Icecast admin/status HTTP endpoints.
- `Audio.Broadcast.Client` — Viewer-side controller for the broadcast worker: nonblocking commands and status snapshots.
- `Audio.Broadcast.ClockedPcm` — Picks PCM blocks from captured frames and fills silence when a loopback source goes idle.
- `Audio.Broadcast.Config` — Configuration shared by the broadcast controller and worker.
- `Audio.Broadcast.Icecast` — Icecast source-client HTTP framing, written from the public protocol documentation.
- `Audio.Broadcast.Meter` — PCM16 little-endian meters and bounded gain/microphone mix.
- `Audio.Broadcast.Native` — Windows-only capture boundary for the broadcast worker.
- `Audio.Broadcast.PcmQueue` — Bounded PCM16 queue between capture and conversion/encoding.
- `Audio.Broadcast.Pipeline` — Capture, mix and encode pump that feeds the broadcast transport.
- `Audio.Broadcast.Protocol` — Bounded command/status protocol between viewer and broadcast worker (credentials never logged).
- `Audio.Broadcast.Server` — Broadcast worker service loop; closes everything it owns when the parent pipe closes.
- `Audio.Broadcast.Session` — Pure broadcast session lifecycle (connect, reconnect, close).
- `Audio.Broadcast.Transport` — Icecast source transport over plain TCP.

### `src/BabyGrid/`

- `BabyGrid.BloomFilter` — Bloom filter for fast "do I have this texture?" checks.
- `BabyGrid.DiskCache` — Local disk cache for BabyGrid textures.
- `BabyGrid.Protocol` — BabyGrid wire protocol: message types and serialization.
- `BabyGrid.Swarm` — BabyGrid swarm management: peer discovery, lifecycle, statistics.
- `BabyGrid.Transfer` — Texture transfer logic for BabyGrid P2P system.
- `BabyGrid.Types` — Core types for the BabyGrid P2P texture distribution system.

### `src/LLAppearance/`

- `LLAppearance.AppearanceDefines` — Avatar appearance defines.
- `LLAppearance.AvatarJoint` — Avatar joint types.
- `LLAppearance.FFI` — C FFI exports for the appearance library: wearable types, texture and mesh indices.
- `LLAppearance.Properties` — QuickCheck properties for the appearance library.
- `LLAppearance.TexLayer` — Texture layer and layer-parameter types for baked avatar textures.
- `LLAppearance.WearableType` — Wearable type enum.

### `src/LLCharacter/`

- `LLCharacter.AnimationStates` — Animation state constants.
- `LLCharacter.BVHConstants` — BVH animation constants.
- `LLCharacter.FFI` — C FFI exports for the character library: joint hierarchy and animation constants.
- `LLCharacter.Gesture` — Gesture types.
- `LLCharacter.HandMotion` — Hand pose types.
- `LLCharacter.Joint` — Skeleton joint hierarchy.
- `LLCharacter.JointState` — Joint state for applied transformations.
- `LLCharacter.KeyframeMotion` — Keyframe animation constants and types.
- `LLCharacter.Motion` — Animation motion types.
- `LLCharacter.Pose` — Pose blending constants.
- `LLCharacter.Properties` — QuickCheck properties for the character library.
- `LLCharacter.StateMachine` — Finite state machine types.
- `LLCharacter.VisualParam` — Visual parameter types.

### `src/LLCommon/`

- `LLCommon.AssetType` — Asset type enumeration with exact numeric codes for FFI compatibility.
- `LLCommon.CallbackList` — Simple callback registration and dispatch.
- `LLCommon.Error` — Simple logging interface (debug, info, warn, error levels).
- `LLCommon.FFI` — C FFI exports for the common library: handle tables for UUID and LLSD values.
- `LLCommon.LLSD` — LLSD, the variant data type Second Life uses for structured data.
- `LLCommon.LLSDSerialize` — LLSD serialization — XML, binary, and notation formats.
- `LLCommon.OffHeapGauge` — Live-byte gauge for buffers allocated outside the GHC heap.
- `LLCommon.Properties` — QuickCheck properties for the common library.
- `LLCommon.Singleton` — Process-wide singletons as IORef globals initialised once.
- `LLCommon.StringUtil` — Small string helpers (trim and friends).
- `LLCommon.Timer` — High-resolution timers and frame timers.
- `LLCommon.Types` — Fixed-width numeric type aliases and shared constants.
- `LLCommon.UUID` — 16-byte UUID type: parse, print, compare, hash, combine.

### `src/LLCoreHttp/`

- `LLCoreHttp.BufferArray` — Scatter/gather HTTP body buffer.
- `LLCoreHttp.Constants` — HTTP status codes, header names, content types and verbs.
- `LLCoreHttp.FFI` — C FFI exports for the HTTP library: request lifecycle.
- `LLCoreHttp.Headers` — Ordered HTTP header list with case-insensitive lookup.
- `LLCoreHttp.Options` — HTTP request options: timeouts, retries, TLS and similar.
- `LLCoreHttp.Properties` — QuickCheck properties for the HTTP library.
- `LLCoreHttp.Request` — Asynchronous HTTP request model with callback completion.
- `LLCoreHttp.Types` — Core HTTP types: status, method, handles.

### `src/LLFilesystem/`

- `LLFilesystem.Dir` — Directory utilities.
- `LLFilesystem.DirGuard` — RAII-style working directory guard.
- `LLFilesystem.DirIterator` — Directory iterator with glob pattern matching.
- `LLFilesystem.DiskCache` — Disk cache management.
- `LLFilesystem.FFI` — C FFI exports for the filesystem library: asset cache and path resolution.
- `LLFilesystem.FileSystem` — File system abstraction.
- `LLFilesystem.LFSThread` — Threaded file system operations.
- `LLFilesystem.Properties` — QuickCheck properties for the filesystem library.

### `src/LLImage/`

- `LLImage.FFI` — C FFI exports for the image library: codec selection and format constants.
- `LLImage.Image` — Core image types, codec enum, and constants.
- `LLImage.ImageFilter` — Image filter types.
- `LLImage.ImageFormats` — Image format handler types.
- `LLImage.MapImageType` — Map image type enum.
- `LLImage.OpenJPEG` — FFI bindings to OpenJPEG for JPEG2000 (J2C) decoding to RGBA.
- `LLImage.Properties` — QuickCheck properties for the image library.
- `LLImage.TGA` — Minimal TGA image loader (pure Haskell, no external dependencies).

### `src/LLMessage/`

- `LLMessage.AssetStorage` — Asset download/upload requests with completion callbacks.
- `LLMessage.AvatarName` — Avatar display-name record.
- `LLMessage.AvatarNameCache` — Cached avatar name lookups with batched fetches.
- `LLMessage.BlowfishCipher` — Blowfish cipher stub.
- `LLMessage.Buffer` — Buffer types for I/O operations.
- `LLMessage.BufferStream` — Buffer stream adapter.
- `LLMessage.CacheName` — Legacy name cache: agent and group names by UUID.
- `LLMessage.ChainIO` — Chain I/O factory interface.
- `LLMessage.ChildRegionCapture` — Capture record for child-region event-queue envelopes.
- `LLMessage.ChildRegionOffer` — Decodes the region-handshake offer that announces a neighbouring (child) region.
- `LLMessage.ChildRegionSend` — Outbound packets sent on a child-region circuit (no movement, teleport or logout).
- `LLMessage.ChildRegionWire` — Bounded framing of child-region UDP traffic using the viewer's own object decoders.
- `LLMessage.Cipher` — Cipher interface and simple implementations.
- `LLMessage.Circuit` — Per-simulator circuit tracking for UDP messages.
- `LLMessage.ClassifiedFlags` — Classified listing flags.
- `LLMessage.CoprocedureManager` — Named pools that queue and run asynchronous coprocedures.
- `LLMessage.CoroHttpUtil` — LLSD-aware HTTP helpers bridging the message and HTTP libraries.
- `LLMessage.DataPacker` — Binary packing/unpacking used for prim data, texture entries and particles.
- `LLMessage.DBStrings` — Database string length constants.
- `LLMessage.Dispatcher` — Keyed dispatch for generic region-to-viewer messages.
- `LLMessage.EventFlags` — Event flags.
- `LLMessage.ExperienceCache` — Experience metadata cache by UUID.
- `LLMessage.ExtendedStatus` — Extended status codes.
- `LLMessage.FFI` — C FFI exports for the message library over one global message-system value.
- `LLMessage.Flags` — Consolidated protocol flag and constant tables.
- `LLMessage.FollowCamParams` — Follow camera parameters.
- `LLMessage.GenericStreamingMessage` — Generic streaming message helpers.
- `LLMessage.Host` — Network host identifier (IP and port).
- `LLMessage.HttpNode` — HTTP node tree for REST services.
- `LLMessage.HttpNodeAdapter` — HTTP node adapter.
- `LLMessage.HttpSDHandler` — HTTP LLSD request handler.
- `LLMessage.InstantMessage` — Instant message types and packing.
- `LLMessage.Invite` — Group invite constants.
- `LLMessage.IOBuffer` — IO buffer pipe for automatic resizing.
- `LLMessage.IOHttpServer` — IO HTTP server types.
- `LLMessage.IOPipe` — IO Pipe system — abstract pipe/chain for network I/O processing.
- `LLMessage.IOSocket` — Socket wrapper types.
- `LLMessage.IOUtil` — IO utility helpers for pipe operations.
- `LLMessage.LLSDMessageBuilder` — LLSD-based message builder.
- `LLMessage.LLSDMessageReader` — LLSD-based message reader.
- `LLMessage.LoginFlags` — Login flags.
- `LLMessage.Machine` — Machine type enumeration.
- `LLMessage.Mail` — SMTP mail helper.
- `LLMessage.MeanCollision` — Collision ("mean collision") event records.
- `LLMessage.MessageBuilder` — Abstract message builder interface.
- `LLMessage.MessageConfig` — Message configuration and server message-flavour negotiation.
- `LLMessage.MessagePrehash` — Message prehash version and common prehashed string names.
- `LLMessage.MessageReader` — Abstract message reader interface.
- `LLMessage.MessageSenderInterface` — Message sender interface.
- `LLMessage.MessageSystem` — Core UDP message system: build, send and receive protocol messages.
- `LLMessage.MessageTemplate` — Message template definitions for the SL UDP protocol.
- `LLMessage.MessageTemplateParser` — Parser for the public message_template.msg format.
- `LLMessage.MessageThrottle` — Message throttling — rate limiting for message types.
- `LLMessage.MsgVariableType` — Message variable type enumeration.
- `LLMessage.NameValue` — Name-value pair system (avatar names, attachment points, sit data).
- `LLMessage.Net` — Network constants and utility functions.
- `LLMessage.NetConstants` — Network constants and types.
- `LLMessage.PackedParticle86` — Decoder for the packed particle-system block, from the public OpenMetaverse protocol description.
- `LLMessage.PacketAck` — Reliable packet acknowledgment tracking.
- `LLMessage.PacketBuffer` — Packet buffer for delayed/resent packets.
- `LLMessage.PacketRing` — Ring buffer for incoming packets with byte statistics.
- `LLMessage.PartData` — Particle-system parameter records.
- `LLMessage.PartSysPacket` — Legacy particle system packet structures.
- `LLMessage.PatchCode` — Terrain patch bitstream decoding (group and patch headers, coefficients).
- `LLMessage.PatchDCT` — Patch DCT constants, header types, and inverse-DCT decompression.
- `LLMessage.Properties` — QuickCheck properties for the message library.
- `LLMessage.Proxy` — SOCKS5 and HTTP proxy support.
- `LLMessage.PumpIO` — Pump IO types.
- `LLMessage.QueryFlags` — Directory search query flags.
- `LLMessage.ReflectionProbe90` — Decoder for the reflection-probe extra parameter block (0x90).
- `LLMessage.RegionFlags` — Region flags and estate constants.
- `LLMessage.RegionHandle` — Region handle encoding (global X/Y packed into 64 bits).
- `LLMessage.SDAppServices` — LLSD app services registration.
- `LLMessage.SDHttpServer` — LLSD-based HTTP server.
- `LLMessage.Service` — Service base class for protocol chain factories.
- `LLMessage.ServiceBuilder` — Service URL builder with RUSS format string substitution.
- `LLMessage.StoredMessage` — Stored message wrapper for async message sending.
- `LLMessage.TaskName` — Task name enumeration.
- `LLMessage.TeleportFlags` — Teleport flags.
- `LLMessage.TemplateMessageBuilder` — Template-based message builder.
- `LLMessage.TemplateMessageDispatcher` — Template message dispatcher.
- `LLMessage.TemplateMessageReader` — Template-based message reader.
- `LLMessage.Throttle` — Bandwidth throttling for message flow control.
- `LLMessage.TransferManager` — Chunked asset/file transfers between viewer and simulator.
- `LLMessage.TransferSourceAsset` — Asset transfer source.
- `LLMessage.TransferSourceFile` — File transfer source.
- `LLMessage.TransferTarget` — Transfer target types.
- `LLMessage.TrustedMessageService` — Trusted message service.
- `LLMessage.UserOperation` — User operation tracking for message-based transactions.
- `LLMessage.VehicleParams` — Vehicle parameter constants.
- `LLMessage.Xfer` — Base xfer (file transfer) types.
- `LLMessage.XferFile` — File-based xfer transfer.
- `LLMessage.XferManager` — File transfer (xfer) sessions over the message system.
- `LLMessage.XferMem` — Memory-based xfer transfer.
- `LLMessage.XferVFile` — Virtual file xfer transfer.
- `LLMessage.XORCipher` — Simple XOR cipher.
- `LLMessage.ZeroCoding` — Zero-code encoding/decoding for SL UDP packets.

### `src/LLPrimitive/`

- `LLPrimitive.FFI` — C FFI exports for the primitive library: texture entries, materials and prims.
- `LLPrimitive.GLTFMaterial` — PBR/GLTF material parameters.
- `LLPrimitive.LegacyObjectTypes` — Legacy object type constants.
- `LLPrimitive.LSLConstants` — LSL script constants.
- `LLPrimitive.Material` — Material properties (normal/specular maps, alpha mode).
- `LLPrimitive.MaterialCodes` — Material type codes.
- `LLPrimitive.MaterialId` — Material identifier (16-byte hash).
- `LLPrimitive.MaterialTable` — Material physics properties table.
- `LLPrimitive.MediaEntry` — Media on prim surfaces.
- `LLPrimitive.ObjectFlags` — Object state flags.
- `LLPrimitive.Primitive` — Core primitive types and network data parameters.
- `LLPrimitive.PrimLinkInfo` — Prim linking constraints.
- `LLPrimitive.PrimTextureList` — Primitive texture entry list.
- `LLPrimitive.Properties` — QuickCheck properties for the primitive library.
- `LLPrimitive.TextureAnim` — Texture animation parameters.
- `LLPrimitive.TextureEntry` — Texture entry for a single face.
- `LLPrimitive.TreeCommon` — Common tree gene structure.
- `LLPrimitive.TreeParams` — Procedural tree parameters.
- `LLPrimitive.TreeSpecies` — Maps legacy tree and grass species indices to their textures.
- `LLPrimitive.VolumeMessage` — Volume parameter serialization.

### `src/LLWindow/`

- `LLWindow.Cursor` — Cursor types.
- `LLWindow.FFI` — C FFI exports for the window library: cursors, key masks, window constants.
- `LLWindow.KeyboardTypes` — Keyboard constants and mask flags.
- `LLWindow.Properties` — QuickCheck properties for the window library.
- `LLWindow.Window` — Window management types.

### `src/LLXml/`

- `LLXml.Control` — Settings system: typed control variables stored as LLSD.
- `LLXml.FFI` — C FFI exports for the XML library: DOM parsing and attribute access.
- `LLXml.Properties` — QuickCheck properties for XML parsing and the settings system.
- `LLXml.XMLRPC` — XMLRPC encoder/decoder for SL login protocol.
- `LLXml.XmlTree` — Pure recursive-descent XML parser and node access.

### `src/Mesh/`

- `Mesh.WorkerClient` — Viewer-side interface to the mesh worker process.
- `Mesh.WorkerMain` — Out-of-process mesh download/decode worker.

### `src/release-stub/Viewer/Release/`

- `Viewer.Release.Endpoints` — Server endpoints this build may contact.

### `src/Renderer/`

- `Renderer.FFI` — Haskell foreign imports for the engine DLL's C API.
- `Renderer.MeshBuffersFFI` — Opaque handles to mesh vertex/index buffers kept outside the GHC heap.
- `Renderer.ParticleWire` — Particle-emitter records in the form the engine accepts.
- `Renderer.ReflectionLayout` — Reflection-probe keys, revisions and observation records.
- `Renderer.ReflectionWire` — Reflection-probe records in the form the engine accepts.
- `Renderer.Types` — Storable instances matching the engine's C structs.

### `src/Texture/`

- `Texture.WorkerClient` — Viewer-side interface to the texture worker process.
- `Texture.WorkerMain` — Out-of-process texture download/decode worker.

### `src/Viewer/`

- `Viewer.AlertMessage` — Decodes simulator alert messages and builds the toast they show.
- `Viewer.AnimationCache` — Downloads and caches animation assets.
- `Viewer.AnimationState` — Animation playback state management and animated bone matrix computation.
- `Viewer.AnimDecode` — Decoder for binary .anim keyframe animation assets.
- `Viewer.Animesh` — Detects animated-mesh linksets and gives them their own skeleton.
- `Viewer.AnimeshAnim` — Animation playback for animated-mesh objects.
- `Viewer.AnnotationOracle` — Replay-side reader for mesh-pick annotation files.
- `Viewer.AnnotationTool` — Mesh-pick annotation tool: records hand-labelled picks as JSON.
- `Viewer.AssetCollect` — Collects asset UUIDs from the scene and issues batched download requests.
- `Viewer.AssetVacuum` — Gathers every asset a captured session used into its bundle so replay needs no network.
- `Viewer.AttachmentRez` — Attachment rez flow: reads the current outfit and asks the region to attach its objects.
- `Viewer.AutoRun` — Hands-free auto-run (Shift+W).
- `Viewer.AvatarAdmitFFI` — FFI wrappers for the engine's avatar-admission computation (render thread only).
- `Viewer.AvatarAttachmentCache` — Tracks nearby avatars' attachments across teleports.
- `Viewer.AvatarCache` — Persists the user's attachments, including HUDs, across teleports and sessions.
- `Viewer.AvatarPrefs` — Avatar preference settings.
- `Viewer.BabyGridWiring` — BabyGrid P2P texture system lifecycle integration.
- `Viewer.BentoMeta` — Periodic recompute of bento attachment flags and baked mesh sizes.
- `Viewer.BetaGate` — Build expiry and update decisions (pure part).
- `Viewer.BetaManifest` — Parses the update manifest JSON.
- `Viewer.BetaUpdate` — Build expiry and update download (IO part).
- `Viewer.BetaVerify` — Checks a downloaded installer (size and SHA-256) before anything may run it.
- `Viewer.BuildPackets` — Message bodies for build actions such as creating a cube.
- `Viewer.CallbackWiring` — Connects UDP and event-queue message callbacks to viewer state (one context record).
- `Viewer.Camera` — Camera math, input state, and coordinate conversion utilities.
- `Viewer.CameraDefaults` — Third-person camera default offsets.
- `Viewer.CameraWall` — Camera collision against walls.
- `Viewer.CamStress` — Camera stress test input (opt-in bench tool).
- `Viewer.CamWave` — Camera sweep input for benchmarks (opt-in).
- `Viewer.Capabilities` — Turns the seed capability into the individual capability URLs.
- `Viewer.ChildObjectState` — Object identity and ordering for child-region scene data.
- `Viewer.ChildRegionHTTP` — Bounded capability HTTP client for child regions.
- `Viewer.ChildRegions` — Starts and manages circuits to neighbouring (child) regions.
- `Viewer.ChildRegionState` — Pure child-region admission and local-ID namespace.
- `Viewer.ChildScene` — Scene registry and object ledger for one child region.
- `Viewer.CircuitHealth` — Observation-only telemetry for a live region circuit.
- `Viewer.CloudParticleTest` — Particle-cloud placeholder shown while an avatar is still loading.
- `Viewer.CofWriter` — Writes the Current Outfit Folder (COF).
- `Viewer.CollectFFI` — FFI for the engine-side scene collection (plain data only).
- `Viewer.CollectJournal` — Pure state transitions for scene-collection event journals.
- `Viewer.CommandSurface` — Typed names for the viewer's command surface.
- `Viewer.Config` — Viewer configuration: structured settings with JSON save/load.
- `Viewer.ConfigOwner` — Single in-memory owner of the settings file; queues whole-file writes off the render thread.
- `Viewer.ConfigWatch` — Watches the settings file and reloads changes.
- `Viewer.CrashBundle` — Builds the local crash report bundle (with the log tail scrubbed).
- `Viewer.CrashMap` — Memory-mapped crash phase and state files read after a crash.
- `Viewer.DevRoot` — Where the viewer's own files go when they are not beside the exe: the per-user folder and the root for developer output.
- `Viewer.DiskCacheCap` — Enforces the size cap on the on-disk asset cache.
- `Viewer.Dpapi` — Windows per-user data protection for the stored login secrets.
- `Viewer.DrawLoopFFI` — Draw-loop kept-mesh set, converted in C++ from frozen keys.
- `Viewer.EEPParser` — Parses region environment (sky, water, day cycle) settings.
- `Viewer.Ellie` — Render-thread coordinator for the Ellie assistant panel.
- `Viewer.EnvironmentSettings` — Renderer-independent decoding for region and parcel environment data.
- `Viewer.EventQueue` — EventQueueGet long-poll client.
- `Viewer.EventQueueManager` — EventQueueGet lifecycle management.
- `Viewer.EvictStage` — Engine-side eviction stage: state access and entry (render thread).
- `Viewer.EvictStageOracle` — Haskell reference for the eviction stage, used to check the engine.
- `Viewer.EvictStageRun` — Runs one eviction stage call per reconcile pass (render thread).
- `Viewer.EvictTier` — Haskell interface to the engine's eviction tiers.
- `Viewer.FeedBuildFFI` — FFI for the engine-side draw-feed builder.
- `Viewer.Foliage` — Procedural 3D foliage mesh generation.
- `Viewer.GeometryOracle` — Writes per-mesh geometry records as JSONL for comparison tools.
- `Viewer.GLTFMaterialCache` — Cache for GLTF/PBR material assets.
- `Viewer.GoldHighlight` — Loads a list of UUIDs to highlight in gold for visual debugging.
- `Viewer.GraphicsPrefs` — Advanced graphics settings.
- `Viewer.GroupNoticeBody` — Group notice text (pure part).
- `Viewer.HttpThrottle` — Global HTTP connection throttle and off-heap HTTP response streaming.
- `Viewer.HudCache` — Persists attached HUDs' state to disk so they appear instantly on the next login.
- `Viewer.HudCacheRead` — Reads the HUD cache back at login.
- `Viewer.HudCacheReadProps` — Content keys and checks for HUD cache reads.
- `Viewer.HudHit` — Screen-space HUD hit testing (where a HUD prim sits on screen).
- `Viewer.HUDInteraction` — HUD interaction: drag handling and pick/hit testing.
- `Viewer.HudKill` — Tombstones for HUDs the user detached, so cached copies are not restored.
- `Viewer.HudLock` — HUD position lock state.
- `Viewer.HudMove` — Pure invariants shared by HUD dragging, persistence, and rendering.
- `Viewer.HudPredict` — Predicts HUD click results locally before the region confirms.
- `Viewer.HUDRaycast` — Exact face and surface coordinates for touches on HUD meshes.
- `Viewer.HudTouchDefer` — Delivers a tap on a cache-restored HUD once the real object exists.
- `Viewer.HudVisibility` — Hide-all-HUDs toggle (F9 or the status-bar button).
- `Viewer.ILDelete` — Interest-list reset request ordering.
- `Viewer.IMDialog` — Instant-message dialog routing (pure part).
- `Viewer.ImportApply` — First-launch import from another viewer: the write side.
- `Viewer.ImportScan` — First-launch import from another viewer: the read side.
- `Viewer.IndoorVolumes` — Indoor lighting volumes from nearby lamps.
- `Viewer.Inventory` — Inventory fetching via capabilities (FetchInventoryDescendents2).
- `Viewer.InventoryBulk` — Parses BulkUpdateInventory and decides which folders become stale.
- `Viewer.InventoryDerived` — Inventory panel derived state, updated per changed folder.
- `Viewer.InventoryDirty` — Hooks that mark inventory folders as changed from network handlers.
- `Viewer.InventoryHandler` — Inventory panel UI event handling.
- `Viewer.InventoryModel` — Pure inventory identity, link projection, and canonical worn-state model.
- `Viewer.LaunchDisposition` — Classifies how the pre-session login menu was launched.
- `Viewer.LaunchManifest` — Redaction and masking helpers for what the viewer prints.
- `Viewer.LegacyMaterialFrame` — Per-frame legacy material data passed to the renderer.
- `Viewer.LegacyReferenceDelta` — Snapshot deltas for legacy material references.
- `Viewer.LegacyRequestQueue` — Immutable request queue pages for legacy material fetches.
- `Viewer.LidCollide` — Diagnostic counter for local-ID reuse across regions (off by default).
- `Viewer.LiveScript` — Scripted live-session steps (developer builds only).
- `Viewer.Login` — Login state machine for Second Life XMLRPC login protocol.
- `Viewer.LoginMachine` — Machine facts reported in the login request (MAC, id0, platform version).
- `Viewer.LoginMenu` — Pure declarative model/render/action layer for the short-lived login menu.
- `Viewer.LoginMfa` — Two-step sign-in with an authenticator code.
- `Viewer.LoginProfiles` — Versioned local login-profile storage and live credential-source resolution.
- `Viewer.LoginProviderTiles` — Sign-in provider cards on the login screen.
- `Viewer.MapSharp` — Texel budget for bump and shine maps (sharp or VRAM-saving), with a GPU-based default.
- `Viewer.MarkerSchedule` — Deterministic frame markers for capture/replay timing (opt-in).
- `Viewer.MaterialCache` — Material asset fetches: one bounded GET, then nearest-first POSTs for misses.
- `Viewer.MaterialReplay` — Material HTTP replay for captured sessions.
- `Viewer.Materials` — GPU resource creation: vertex/index buffers, material variants.
- `Viewer.MeshCache` — Mesh asset download, decode, and GPU buffer cache.
- `Viewer.MeshDecode` — Decoder for Second Life mesh asset binary format.
- `Viewer.MeshKey` — Compact unboxed map key for mesh UUIDs.
- `Viewer.NameLookup` — Name lookups for the parcel owner and group shown in About Land (pure part).
- `Viewer.NameRequestBatch` — Batches UUIDNameRequest messages (pure part).
- `Viewer.NativeTextureProjection` — Texture projection staging and preparation (render thread).
- `Viewer.NetCapPrivacy` — Privacy filter applied when network captures are recorded.
- `Viewer.NetworkCapture` — Network capture writer for replay tooling.
- `Viewer.NetworkReplay` — Network capture reader for replay tooling.
- `Viewer.ObjectPicking` — Object picking: left-click ray casting, alt-click orbit, right-click context menu.
- `Viewer.Oracle` — Per-avatar mesh and face data dump to JSON (diagnostic).
- `Viewer.OracleCompare` — Comparison helpers that treat NaN and signed zero correctly.
- `Viewer.OraclePhase` — Render-thread phase allocation table.
- `Viewer.OutfitStore` — Server-side outfits stored in the My Outfits folder.
- `Viewer.ParcelMusic` — Parcel music URL change from the DJ panel (IO part).
- `Viewer.ParcelMusicCore` — Parcel music URL change (pure part).
- `Viewer.ParcelMusicTap` — Hooks between the DJ panel and the parcel music write.
- `Viewer.ParcelPoll` — When to ask the region which parcel the avatar is on.
- `Viewer.ParticleFrame` — Prepares particle emitters for the frame.
- `Viewer.ParticleParent` — Resolves a particle emitter's parent position and rotation.
- `Viewer.ParticlePublication` — Publishes particle emitter state from the network thread to the frame.
- `Viewer.ParticleWireLedger` — Tracks which particle emitters were sent to the engine.
- `Viewer.PayPrice` — Pay window rules (amounts and buttons).
- `Viewer.PeopleProtocol` — People directory request and reply payloads.
- `Viewer.PetAnimPos` — Lets a pet's animation position keys win over mesh joint-position overrides.
- `Viewer.PickDesc` — Profile pick description rows (pure part).
- `Viewer.Platform` — Platform-agnostic windowing interface.
- `Viewer.PoolSizing` — Haskell side of the engine's single thread-pool sizing rule.
- `Viewer.PreSession` — Short-lived standalone login-menu phase.
- `Viewer.PrimGeom` — Primitive geometry: cube mesh, scene object transforms, draw builders.
- `Viewer.PrimMesh` — Prim mesh generation for basic SL prim types.
- `Viewer.Properties` — QuickCheck properties for mesh skin parsing, weights and animation.
- `Viewer.QueueForce` — Writes worker queues fully evaluated so worker threads never force shared thunks.
- `Viewer.QueueMerge` — Publish rules for the texture and mesh worker queues.
- `Viewer.RadiusProbe` — Diagnostic probe for object radius (off by default).
- `Viewer.RefitDemoteQueue` — Queue for asynchronous texture demotion.
- `Viewer.RefitScanFFI` — FFI for the engine-side texture refit scan.
- `Viewer.ReflectionActivation` — Whether local reflection probes are enabled.
- `Viewer.ReflectionDelivery` — Hands environment data to the reflection system.
- `Viewer.ReflectionFrame` — Prepares reflection probes for the frame.
- `Viewer.ReflectionLedger` — Tracks which reflection probes were sent to the engine.
- `Viewer.ReflectionPublication` — Publishes reflection-probe state from the network thread to the frame.
- `Viewer.Release` — Release name and version for this source tree.
- `Viewer.ReplayAssets` — Per-capture asset store and lookup order for replay.
- `Viewer.ReplayCounts` — Replay cursor counts for the per-frame trajectory line.
- `Viewer.ReplayDriver` — Per-frame driver for network replay.
- `Viewer.ReplayEgressPolicy` — Blocks non-local network traffic while replaying.
- `Viewer.ReplayHttpClient` — HTTP client wrapper that respects the replay egress policy.
- `Viewer.ReplayMotion` — Deterministic motion input for replay.
- `Viewer.ReplayProcess` — Process-spawn wrapper used during replay.
- `Viewer.ReplaySocket` — Socket wrapper that respects the replay egress policy.
- `Viewer.ReplaySocketByteString` — Socket send wrappers that respect the replay egress policy.
- `Viewer.RetryBudget` — Retry budgets for asset downloads (pure part).
- `Viewer.RLV` — RLV command parser and protocol handler.
- `Viewer.RLVEarly` — Queues RLV commands that arrive before startup finishes.
- `Viewer.RLVLocks` — RLV attachment and outfit locks.
- `Viewer.RLVState` — RLV restriction state tracking.
- `Viewer.S2gPetWatch` — Tells the engine which animated pets to report on (report only).
- `Viewer.SafeFile` — File operations that keep slow disks from stalling the GHC runtime.
- `Viewer.SceneBuffer` — Spillover buffer for incoming scene data.
- `Viewer.SceneCullFFI` — Haskell side of the engine's scene cull.
- `Viewer.SceneDoubleBuffer` — Double-buffered copy of the scene kept by a worker thread.
- `Viewer.SceneFFI` — Storable instances for CSceneObject/CTextureEntry/CVolumeParams.
- `Viewer.SceneHealth` — Runtime checks comparing what is drawn with what should be drawn.
- `Viewer.SceneRegionGuard` — Child-region admission around scene updates.
- `Viewer.SceneResolve` — Scene resolution: turns scene objects into drawable records.
- `Viewer.SceneTypes` — Scene-object types for the viewer.
- `Viewer.Scout` — Ranks grid regions by live avatar count.
- `Viewer.ScriptPermissions` — Script permission prompts (pure part).
- `Viewer.ScriptPrompts` — Script prompts the region asks the viewer to show (load URL, dialogs and similar).
- `Viewer.SculptCache` — Sculpt map download, decode, and mesh generation cache.
- `Viewer.SelfAppearanceRestore` — Restores the user's own face data after a teleport.
- `Viewer.SelfAvatarShelter` — Keeps the user's own avatar drawn while arriving in a region.
- `Viewer.SessionCleanup` — Session cleanup: TP restart (fast path) and normal logout.
- `Viewer.SessionDeath` — Dead-session detection: a dropped session ends at the login screen with a readable reason.
- `Viewer.SightedAssets` — Asset fields recovered from the engine's scene store.
- `Viewer.Skeleton` — Avatar skeleton hierarchy and attachment point positioning.
- `Viewer.SkyCompute` — Convert a sun direction vector into SkyParams + EnvironmentParams.
- `Viewer.SlimSpine` — Compact object store kept outside the GHC heap.
- `Viewer.SmallFileWriter` — Writes small files off the render thread.
- `Viewer.Splash` — Startup splash window on its own thread.
- `Viewer.StandingAvatarInstruments` — Read-only counters for the standing-avatar delivery path.
- `Viewer.StrictPublish` — Fully evaluated publish for an IORef read by another thread.
- `Viewer.TeleportFailurePolicy` — Pure policy for a failed teleport request.
- `Viewer.TeleportFFI` — FFI bindings for the C++ teleport state machine.
- `Viewer.TeleportHandler` — Teleport handler — C++ state machine backend.
- `Viewer.TeleportResume` — Teleport resume: save/restore circuit state across process restarts.
- `Viewer.TeleportSplashPolicy` — Pure close decision for the post-present teleport splash handover.
- `Viewer.Terrain` — Terrain heightmap assembly from region LayerData.
- `Viewer.TerrainCache` — Per-region terrain heightfield cache: a small LRU keyed by region handle.
- `Viewer.TestMode` — Automated visual regression test mode.
- `Viewer.TextureAnimPublication` — Forwards texture animation settings to the engine.
- `Viewer.TextureCache` — Texture download, decode, and upload cache.
- `Viewer.TextureEntry` — TextureEntry binary parser for ObjectUpdate packets.
- `Viewer.TexturePriorityView` — One directory of all texture UUIDs used for priority ordering.
- `Viewer.UdpCircuit` — UDP receive loop, message dispatch and circuit upkeep for the current region.
- `Viewer.UIFFI` — FFI bridge that sends the UI command list to the engine and reads events back.
- `Viewer.UITypes` — Declarative UI command/event types for ImGui integration.
- `Viewer.VisualCorpusR9` — Optional bounded launch checkpoints for visual comparison runs.
- `Viewer.VisualParamData` — Visual parameter definitions (generated from avatar_lad.xml).
- `Viewer.VisualParams` — Visual parameter decoding, driver cascade, and distortion accumulation.
- `Viewer.Voice` — Voice data channel messages (spatial position, mute, gain).
- `Viewer.VoiceFFI` — FFI bindings to libdatachannel for WebRTC voice.
- `Viewer.VoiceWebRTC` — WebRTC voice: peer connections, SDP and ICE exchange.
- `Viewer.Volume` — Prim geometry from volume parameters (profile swept along a path).
- `Viewer.WaterPlane` — Water surface plane: GPU buffers + per-frame draw submission.
- `Viewer.Win32` — Minimal Win32 FFI for window creation, message pump, and timers. x64 only.
- `Viewer.WndProc` — Window procedure: handles Win32 messages for input, camera, and UI.
- `Viewer.WorldClick` — What a left-click on an in-world object does.
- `Viewer.XCB` — XCB windowing FFI for Linux.

### `src/Viewer/Ellie/`

- `Viewer.Ellie.CliOAuth` — Browser-authenticated vendor-CLI adapter for Ellie.
- `Viewer.Ellie.Config` — Strict, non-secret configuration for Ellie's production providers.
- `Viewer.Ellie.OpenAI` — OpenAI Responses API adapter for Ellie.
- `Viewer.Ellie.Providers` — Ellie's provider roster: which providers exist, which one is live, whether each one is signed in, and how to switch between them at runtime.
- `Viewer.Ellie.Types` — Capability-free data owned by the Ellie panel and provider worker.
- `Viewer.Ellie.Worker` — Worker boundary for Ellie's provider calls.

### `src/Viewer/Frame/`

- `Viewer.Frame.ArrLat` — Avatar arrival latency diagnostic (off by default).
- `Viewer.Frame.AutoTP` — Scripted teleport sequence for tests.
- `Viewer.Frame.AvatarAdmitJournal` — Avatar admission deltas read from one published snapshot.
- `Viewer.Frame.AvatarAdmitSelect` — Chooses which avatars stay resident under memory pressure.
- `Viewer.Frame.AvatarBudget` — Avatar render budget (maximum fully drawn avatars).
- `Viewer.Frame.AvatarClosure` — Shared helper for avatar admission and readiness.
- `Viewer.Frame.AvatarResidency` — Memory-bounded budget for keeping avatars resident off screen.
- `Viewer.Frame.BottleneckMap` — Live per-phase bottleneck map.
- `Viewer.Frame.CollectArrivals` — Scans newly arrived scene objects for collection.
- `Viewer.Frame.CollectDiag` — Diagnostics for scene collection drift.
- `Viewer.Frame.CollectInfr` — Builds effective texture sets for scene collection.
- `Viewer.Frame.DrawCacheBuilt` — Tracks whether the draw cache holds a real build.
- `Viewer.Frame.DrawEmit` — Per-face and per-object draw command emitters.
- `Viewer.Frame.DrawLoop` — Pure helpers used by the draw loop body.
- `Viewer.Frame.DrawLoopBody` — The per-frame draw loop body.
- `Viewer.Frame.DrawLoopParity` — Parity harness for incremental draw-loop changes.
- `Viewer.Frame.DrawRecOracle` — Optional draw-record dumps for comparison tools (no cost when off).
- `Viewer.Frame.FrTexRoll` — Rolling frame texture refresh settings.
- `Viewer.Frame.FrustSplit` — Frustum phase timing split.
- `Viewer.Frame.GcSyncWitness` — Measures GC synchronisation stalls on the render thread.
- `Viewer.Frame.HealthReport` — Prints one compact health summary once the scene settles.
- `Viewer.Frame.HudRender` — Builds HUD draws for the frame.
- `Viewer.Frame.LampProbe` — Lamp lighting probe (off by default).
- `Viewer.Frame.MeshEviction` — Render-thread mesh eviction tiers and protect sets.
- `Viewer.Frame.NameTagFast` — Fast name-tag building.
- `Viewer.Frame.PanelSubmit` — Builds the frame's panel UI commands and submits them.
- `Viewer.Frame.PerfCsvWriter` — Writes performance CSV rows off the render thread.
- `Viewer.Frame.PerfTrace` — Per-frame performance trace block.
- `Viewer.Frame.PhaseLeaf` — Leaf-phase timing probes.
- `Viewer.Frame.ProtectStage` — Haskell interface to engine-side mesh protect sets.
- `Viewer.Frame.ResolveSplit` — Scene-resolve timing split.
- `Viewer.Frame.RetainedDraw` — Incremental draw dispatch: state and classification.
- `Viewer.Frame.SelfCheck` — Completeness check for the user's own avatar after teleports.
- `Viewer.Frame.SelfHoleFill` — Re-requests the user's attachment parts the region never sent.
- `Viewer.Frame.SeMax` — Prints the parallelism ceiling (total time over pinned time).
- `Viewer.Frame.SnapSplit` — Snapshot timing split.
- `Viewer.Frame.Stamp` — Marks drawn and kept-visible meshes for cache aging.
- `Viewer.Frame.StampKept` — Periodic touch pass for kept-visible meshes.
- `Viewer.Frame.TelPhase` — Spreads periodic diagnostic work across frames so it does not stack on one frame.
- `Viewer.Frame.ThreadCpuAttr` — Per-phase CPU time for the render thread.
- `Viewer.Frame.TpShed` — Drops scene data for the region left after a teleport.
- `Viewer.Frame.UIEventDispatch` — Dispatches the frame's UI events.
- `Viewer.Frame.UIEventTail` — Handles the remaining UI events after the main dispatch.
- `Viewer.Frame.UploadWork` — Starts and ends the work behind the window "Upload a model", and hands its pictures to the engine.
- `Viewer.Frame.ViewerStateInit` — Creates per-session state references.
- `Viewer.Frame.VisCore` — Visible-set computation in one merge pass.
- `Viewer.Frame.VisPhase` — Visible-set phase run in the engine.
- `Viewer.Frame.VramFill` — VRAM fill and frame-latency instruments.

### `src/Viewer/GUI/`

- `Viewer.GUI.AreaSearch` — Area search panel (objects nearby).
- `Viewer.GUI.AvatarEditor` — Avatar shape/appearance editor with slider-based customization.
- `Viewer.GUI.BetaPref` — Update setting in Preferences.
- `Viewer.GUI.Broadcast` — Broadcast (DJ streaming) panel.
- `Viewer.GUI.BuildTools` — Build tools panel: object property editing, texture picker, color picker, link/unlink, object contents, land tools, and measurement display.
- `Viewer.GUI.CameraGuide` — The first-launch camera guide.
- `Viewer.GUI.CameraGuideMarker` — The camera guide's "Show at launch" marker file.
- `Viewer.GUI.ChatPanel` — Group IM chat panel with per-session tabs, unread badges, typing indicators, and per-participant mute.
- `Viewer.GUI.Components` — Shared product geometry and semantic components.
- `Viewer.GUI.CrashConsent` — Crash report consent window and preference.
- `Viewer.GUI.Derender` — Derender panel: manage derendered objects, avatars and particles.
- `Viewer.GUI.DJStats` — DJ-panel stream-stats poller.
- `Viewer.GUI.EllieRows` — Provider cards shared by the Ellie panels.
- `Viewer.GUI.Emoji` — Emoji shortcode to Unicode conversion for chat.
- `Viewer.GUI.EventHandlers` — UI event dispatch to viewer actions.
- `Viewer.GUI.EventSearch` — Event Search panel — browse and search in-world events.
- `Viewer.GUI.FilterBox` — Search boxes that filter as you type.
- `Viewer.GUI.FirstRunConsent` — First-run questions card.
- `Viewer.GUI.GroupSearch` — Group Search panel — search for groups by name.
- `Viewer.GUI.GroupTitle` — Group IM session titles.
- `Viewer.GUI.ImportDialog` — First-launch "bring over from another viewer" window.
- `Viewer.GUI.InventoryRows` — Inventory panel browse rows, rebuilt only when inventory changes.
- `Viewer.GUI.LandRows` — About Land table rows, pure.
- `Viewer.GUI.MessageWiring` — Inbound message wiring: UDP callbacks → GUIState mutations.
- `Viewer.GUI.OnAir` — Now-playing info read from the stream.
- `Viewer.GUI.PanelContext` — Existing per-frame view data, isolated to let view modules avoid importing Panels.
- `Viewer.GUI.Panels` — Panel rendering and the list of panels drawn each frame.
- `Viewer.GUI.PanelSpec` — The single authority for named panel surfaces and top-level transient windows.
- `Viewer.GUI.PanelState` — Shared GUI state for all panels.
- `Viewer.GUI.ParcelMediaForm` — About Land: the General / Media tabs.
- `Viewer.GUI.PeopleController` — IO boundary for the pure People controller.
- `Viewer.GUI.PeopleModel` — Pure People query/view controller.
- `Viewer.GUI.PeoplePanel` — People panel window.
- `Viewer.GUI.PeopleSearch` — People Search view built from the shared components.
- `Viewer.GUI.PlacesSearch` — Places Search panel — search for parcels/locations by name.
- `Viewer.GUI.Preferences` — Enhanced Preferences panel with categorized tabs, search-as-you-type, graphics presets, and JSON export/import.
- `Viewer.GUI.ProfileEdit` — Profile edit + Save, pure.
- `Viewer.GUI.RLVPanel` — RLV Status Panel — displays active RLV restrictions with source objects, allows clearing restrictions, toggling RLV on/off, and shows exception lists.
- `Viewer.GUI.ScriptEditor` — Read-only script viewer/editor module.
- `Viewer.GUI.StatusBar` — Status bar view (pure).
- `Viewer.GUI.TieredFilter` — Type-to-filter ranking for list panels (Favorites / Saved Locations).
- `Viewer.GUI.UnifiedSearch` — Unified search window.
- `Viewer.GUI.UploadPanel` — The window "Upload a model" inside the viewer: its state, its events, the file dialog.
- `Viewer.GUI.UploadWindow` — The window "Upload a model", pure: what it shows and what a click means.
- `Viewer.GUI.ViewRect` — The visible world rectangle left between docked panels.
- `Viewer.GUI.WidgetIds` — Widget-ID band allocation.
- `Viewer.GUI.WorldMap` — World Map panel — zoomable 2D region grid with search and click-to-teleport.

### `src/Viewer/Mesh/`

- `Viewer.Mesh.CoACD` — Pure Haskell approximate convex decomposition (CoACD-style).
- `Viewer.Mesh.ColladaLoader` — Pure Haskell COLLADA (.dae) mesh loader.
- `Viewer.Mesh.Components` — Connected component detection for triangle meshes.
- `Viewer.Mesh.Convexity` — Convex hull computation (3D Quickhull) and convexity testing.
- `Viewer.Mesh.Decimation` — Mesh decimation by grid welding.
- `Viewer.Mesh.Decomposition` — Smart decomposition pipeline for physics meshes.
- `Viewer.Mesh.FBXLoader` — FBX mesh import module.
- `Viewer.Mesh.GLTFLoader` — Pure Haskell glTF 2.0 loader (.gltf + .glb).
- `Viewer.Mesh.HullSerialize` — SL-format hull serialization to LLSD.
- `Viewer.Mesh.OBJLoader` — Pure Haskell OBJ mesh loader.
- `Viewer.Mesh.SiblingFile` — Which files a model file may name: only those beside it, or in a folder beside it.
- `Viewer.Mesh.Types` — Triangle mesh types for import and upload.
- `Viewer.Mesh.Upload` — Mesh upload request construction.

### `src/Viewer/Skinning/`

- `Viewer.Skinning.AnimBlob` — Serialisation for the engine-side animation asset registry.
- `Viewer.Skinning.AnimUnitShadow` — Animation diagnostic shadow (off by default).
- `Viewer.Skinning.AvatarSlot` — Marshalling for the engine-side per-avatar appearance slot.
- `Viewer.Skinning.PaletteEngine` — Bone palette buffers for skinned rendering.
- `Viewer.Skinning.PalettePush` — Recovery policy for palette uploads.
- `Viewer.Skinning.SkinWorkerPool` — Worker pool for skinning preparation.

### `src/Viewer/Suite/`

- `Viewer.Suite.Menu` — Suite menu model read from the menu file.
- `Viewer.Suite.Render` — Suite window frame (pure, state to UI commands).
- `Viewer.Suite.Run` — Runs Suite actions.

### `src/Viewer/Upload/`

- `Viewer.Upload.Accessor` — The number tables of a glTF file, checked once against the end of their buffer and then read.
- `Viewer.Upload.Asset` — What a mesh asset is made from, what comes out, and why a model may not become one.
- `Viewer.Upload.Bones` — The bone names a rigged mesh may use in Second Life.
- `Viewer.Upload.Check` — What a creator should know about a model before it is uploaded, and how to put it right in Blender.
- `Viewer.Upload.Corners` — What happens to the points and triangles of one part on the way from the file into the scene.
- `Viewer.Upload.Cost` — How heavy a mesh is: two of the three weights that make its land impact.
- `Viewer.Upload.Encode` — Writes a checked model as the bytes of a Second Life mesh asset.
- `Viewer.Upload.Glb` — Reads the files Blender writes (.glb, .gltf) into a scene.
- `Viewer.Upload.Leaves` — Fewer and larger leaves for the lower levels of a tree, or of anything else that is mostly loose cards.
- `Viewer.Upload.Levels` — Makes the lower levels of detail that a model does not bring (over `engine/upload_levels.cpp`).
- `Viewer.Upload.Look` — The work behind the upload window: reads the file, reads it again when it changes, and draws the pictures.
- `Viewer.Upload.Model` — What a model file holds once it is read.
- `Viewer.Upload.Pack` — Numbers the way a mesh asset stores them: 16 bits each, lowest byte first.
- `Viewer.Upload.Picture` — The kind and size of a picture from the first bytes of its file.
- `Viewer.Upload.Plan` — From the objects of a file to the assets that have to be uploaded, and where each object goes.
- `Viewer.Upload.Preview` — Pictures of a model for the upload window, drawn without the graphics card.
- `Viewer.Upload.Prove` — The proof that an asset holds what it was made from.
- `Viewer.Upload.Rig` — Hangs a mesh with bones on the body that everybody wears in Second Life.
- `Viewer.Upload.SafeJson` — Looks over JSON written by strangers before the parser gets it.
- `Viewer.Upload.Shape` — Small work on points and triangles that the writer of assets, the rig and the plan share.
- `Viewer.Upload.Shown` — The plain data that the upload window and the work behind it exchange.
- `Viewer.Upload.Solid` — The physics shapes that a creator can choose from, and the numbers and words beside a model.
- `Viewer.Upload.Words` — Words for creators: numbers the way people say them, and what the reader of model files has to say.
- `Viewer.Upload.Wrap` — The few points that wrap a shape.
