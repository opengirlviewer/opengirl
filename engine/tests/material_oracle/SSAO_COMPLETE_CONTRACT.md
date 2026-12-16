# SSAO/depth dependency and observer successor

This supersedes the incomplete preparation status in SSAO_CLOSURE_INCOMPLETE.md for the source changes described here. Component compilation/CPU controls are separate from connected execution, occupancy, image correctness and power.

## Renderer changes authorized by ON1 seq180

Only imageInfos[0] and blurInfos[1] depth descriptor layouts change5→4, matching the graph's actual swapchain depth input. Normal/noise/rawAO descriptors stay5. Each SSAO and blur render pass now has two global external dependencies: EXTERNAL→0 fragment shader/read (128/32) to color output/write (1024/256), and0→EXTERNAL color output/write to fragment shader/read. dependencyFlags stays0; no BY_REGION because blur/neighborhood sampling crosses framebuffer locations. Incoming scope protects reusable AO targets from preceding fragment reads; outgoing scope makes color writes available/visible to later blur/lighting reads. Initial/final layouts, CLEAR/STORE, shaders, settings and scheduling remain unchanged. Exact separate depth/dependency patches and Vulkan1.4.350 bindings accompany the packet.

## Native observation

SSAO TU uses existing actual wrappers for both render passes, descriptor allocation/write/pool destruction, graphics pipeline creation/destruction/binds, descriptor binds, dynamic viewport/scissor, typed pushes and both nonindexed draws. The renderer call arguments are forwarded once. Unknown command/pipeline/resource identities retain existing gaps. Set0's unclassified Scene marker is not a positive Scene input: shader hashes select the SSAO family first.

Role5 encloses actual noise initialization and both render-pass creations, ending before pipeline creation. It records the actual64-byte4x4 RGBA8 map/upload/unmap bytes plus digest, three existing begin/operation/end/submit/queue-idle groups, and complete dependency tables. No wait or memory allocation is added by observation. The pipeline registry retains actual creation snapshots before Start and emits their complete operands on use.

Two extra dependency rows increase the prior27-record scope proposal to29: retained619+29=648/768 projection. This is not runtime fit proof. Command generations project55+3=58/64. Both pipeline snapshots remain in existing128 registry, not prelude.

## Fixed storage and manifests

2048 immutable object entries, history256, prelude768, combined resource ceiling1MiB. Compiled helper:470896 object/history/pass/counter +302120 prelude/commands=773016 bytes; increase271360. Existing input242336 and pipeline98304 stores remain separately accounted. Streams32*16384*384=201326592 bytes, captures and public ABI unchanged. Masks use512 bytes on exporter stack,256 above old mask stack; exporter remains one nonwaiting owner.

Header29 manifest version2 advertises4 pages/32 words/2048 bits. Subtype33 pages: created0/1 then retired0/1, each16 words, exact census/header/epoch/type/index/count/offset/previous-ordinal joins. Terminal30 requires all4 pages and last ordinal. Missing/failed/duplicate/cross-epoch pages cannot imply completion. Old1024/640 census or old manifest version rejects under this closure. Every descriptor write retains its own immutable generation and successful retirement semantics.

Per-frame SSAO adds five write definitions and (after first replacement) five retirements, plus two of each generic use/bind/unclassified Scene/pipeline/viewport/scissor/push/draw/pass record, approximately28 rows before new creation/prelude/manifest emissions. All per-thread output remains retained; no filtering. Actual occupancy remains a connected gate, not this projection.

## Checker

Exact baseline hashes select SSAO and blur families; R8_UNORM is explicitly color/R/one-byte, not a generic format fallback. Typed pushes are3f+uint+4f32 bytes and4f16 bytes; dimensions, finite values, sample count and layout/range joins remain strict. Full actual coverage and complete depth/normal/noise/AO producer chains are required. Blur requires an actual SSAO writer; lighting's dynamic binding4 requires an actual blur writer. White fallback retains its separate actual1x1 content proof.

Every nonindexed descriptor version is checked through its own actual submit/fence completion; later frame rewrites do not invalidate a completed earlier use. Images needed by captures retain the longer lifetime checks. Actual dependency tables control per-pass fragment-read visibility, separately from finalLayout. Noise copy joins actual bytes/digest, staging range, exact4x4 format, barriers, successful queue completion, retirement and overwrite exclusion.

Focused controls include actual helper masks/bounds/workload, real descriptor/renderpass method blocks with minimal class/fake Vulkan, actual helper noise production plus malformed copy/completion/bytes, typed/reflected inputs, global dependency negatives and descriptor lifetime negatives. Minimal-class call tests are not full SSAO TU execution; the provider build binds the real TU. Old source/layout failures and all original records remain preserved. No old full lighting181 evaluation or GPU run is included.
