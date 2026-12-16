# Pipeline operands — validation successor of native3ae

No renderer/shader behavior, public structure/signature, resource-table, stream or capture change. The existing vkCreateGraphicsPipelines call executes once. A successful returned pipeline retains its actual additional operands; unsupported arrays/chains remain incomplete. The existing pipeline destruction/lifetime registry remains authoritative.

## Internal fixed bytes and rows

PipelineOverwrite is 768 bytes: eight uint64 identity words then 176 uint32 operand words. 128 immutable pipeline slots add exactly 98,304 bytes (96KiB), below the authorized131,072-byte addition. Actual helper sizeof: pipelines167,936, input caches65,696, scene-set registry8,704; sum242,336, formerly144,032. Existing object/history/prelude subtotal489,112 is separate and unchanged. Record payload201,326,592 and capture payload268,435,456 are unchanged; their448MiB sum excludes metadata. The final provider audit enumerates every validation object's writable static/TLS section, including J7, to account for the remaining unchanged stores and alignment.

Active first export per pipeline/epoch adds four kind40/schema4/sub32 rows. Each has raw pipeline[2], generic generation[3], local slot[4], total768[5], offset[6], bytes192[7], payload[8..31]. Complete ordered offsets0/192/384/576 are mandatory. Partial export stays unavailable; no dropped-row exemption.

Named pre-Start scopes add table2 to existing op22: six152-byte chunks (last8) beside legacy tables0/1. Thus each scoped pipeline adds six existing prelude slots and six export rows. Capacity608 stays fixed; saturation remains a retained failure. Scope/census and global stopped/history gates remain mandatory. This is an occupancy cost, not proof of future fit.

Identity words: version1, raw handle, generic object generation, local pipeline slot, capture epoch, actual OS thread, post-call creation-observation QPC, completeness. Generic creation origin precedes this snapshot. Immutable late export is distinct from creation. InputPipeline publishes only a complete live local slot; generation reuse cannot read retired slots.

Operand words:
- 0 presence bits assembly1/blend2/depth4/multisample8/raster16/dynamic32/tessellation64;1 unsupported mask.
- 2..4 assembly flags/topology/restart.
- 5..9 blend flags/logic-enable/logic-op/attachment-count/pointer-presence;10..13 float32 constants.
- 14..21 depth flags/test/write/compare/bounds-enable/stencil-enable/min/max bits;22..28 front and29..35 back fail/pass/depthFail/compare/compareMask/writeMask/reference.
- 36..45 sample flags/count/shading/min bits/mask-present/word-count/two mask words/alphaCoverage/alphaOne. Absent mask is explicitly absent, not fabricated all-ones data; Vulkan default is interpreted in the checker.
- 46..52 raster flags/depthClamp/depthBias/constant/clamp/slope/lineWidth bits;53..54 tessellation flags/patch points;55 dynamic count.
- 64..127 eight attachment records, each blendEnable/srcColor/dstColor/colorOp/srcAlpha/dstAlpha/alphaOp/writeMask.
- 128..135 dynamic enumerants;160 vertex flags,161 viewport flags,162 pipeline flags. All other words zero.

Unsupported mask bits: top chain1, assembly chain2, blend chain4, blend array8, depth chain16, sample count32, sample chain64, raster chain128, tessellation chain256, dynamic chain/count/pointer512. Optional absent state stays explicitly absent. Array reads are bounded before dereference; no hook allocation, file I/O or wait is added.

## Evidence limits

Actual-wrapper and actual-prelude helpers use fake Vulkan and bounded model sinks. Their controls do not establish real pipeline execution, synchronization or pixel power. Normal177 has no new state and remains unavailable. OA1 must use the full matching checker and baseline-normal56. No GPU or provider-load authorization follows from this component.
