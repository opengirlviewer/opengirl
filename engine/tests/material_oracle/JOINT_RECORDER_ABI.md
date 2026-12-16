# Native joint recorder v1 â€” implementation contract

Source baseline fc73704d6e42c302cb3c9bed7aa91fd41d4a9d35. Validation only; shipping 6b60 unchanged. Header joint_recorder.h is the C wire contract. This first publication freezes the interface, not an executed recorder result.

32 streams Ã— 4096 records Ã— 384 bytes = 50,331,648 bytes. Stream ownership is one actual OS thread per recording session, assigned by bounded atomic registration. More than 32 threads rejects admission and sets overflow; no stream recycling. Eight retained capture slots Ã— 32 MiB = 268,435,456 bytes maximum GPU staging, allocated only during quiescent setup. Total record plus capture payload 318,767,104 bytes. Metadata has a separate fixed upper bound of 1 MiB; total recorder/staging budget 319,815,680 bytes. No dynamic hot-path growth. Native plus external Haskell emitting threads share the 32-stream maximum.

Hooks use single-writer slots, release publication and an atomic admission/active-writer protocol. No new engine/resource/queue locks, formatting, file I/O or waits in observation hooks. Stop closes admission; export is permitted only after active writers are zero. Quiescent start/reconfiguration is an explicit caller precondition; export cannot race a restart. Recorder atomics incur unmeasured overhead.

All 48 record words are uint64; size 384, alignment 8. Header 640, config/fault scope 128, capture metadata 512. Unknown identities have cleared validity bits; zero is not an invented owner. The selected Haskell iteration and external event ordinal travel separately from native publication job. Native producer/thread/clock/eventOrdinal are assigned by the recorder. OA1 supplies the real STM order, event version and UUID in external payload; eventOrdinal is observation order and cannot replace STM ordering. A Haskell emitter invokes Emit on committed immutable snapshots after STM commit, never inside retryable STM and must not perform file logging in the measured interval.

Common identity words: kind, valid, eventOrdinal, producer, threadId, clockTicks, iteration, externalOrdinal, job, command, commandGeneration, pass, material (full handle), slot, fenceEpoch, submit. External records reserve kind=1; data[0]=OA1 subtype, [1]=STM ordinal, [2]=version, [3:4]=UUID little-endian words, [5]=owner, [6]=positive visible count, [7]=cause mask; [8:31] subtype-specific values. OA1 must freeze its subtype table and transaction semantics before connection. Native hooks never infer these identities from a pointer, firstInstance or CPU frame counter.

Native payloads:
- DESC_ALLOC/FREE: [0]=set, [1]=pool, [2]=reserved zero; the common ALLOC eventOrdinal is its allocation identity, [3]=result. Allocation/free intervals identify handle reuse.
- DESC_WRITE: [0]=call ID, [1]=branch (1 locked/2 unlocked), [2]=device, [3]=dstSet, [4]=binding, [5]=array element, [6]=descriptor type, [7]=count, [8]=imageView, [9]=sampler, [10]=layout, [11]=buffer, [12]=offset, [13]=range, [14]=UBO snapshot ID, [15]=logical texture handle. One final argument record per write. UBO_BYTES carries byte offset/count then up to 232 raw bytes, linked by snapshot ID. Vulkan update returns void. A separate DESC_WRITE row with data[0]=call ID and data[30]=1 follows the actual return; it has no descriptor tuple.
- BIND: [0]=bind point, [1]=layout, [2]=firstSet, [3]=setCount, [4]=set, [5]=dynamicOffsetCount. Current content is the last actual write preceding consuming execution, not necessarily the write at recording time.
- DRAW: [0]=direct/indirect, [1:6]=actual indexed draw arguments or buffer/offset/count/stride; [7]=effective selected set. DRAW_OWNER independently maps source localId to emitted transform range; firstInstance is not localId.
- COMMAND: [0]=begin/end/reset, [1]=result, [2]=level. Command generation is an explicit recording epoch; cached execution retains it.
- EXECUTE: [0]=secondary, [1]=secondary generation, [2]=cached flag. Common command names primary. Order within primary is explicit.
- SLOT_WAIT: [0]=fence, [1]=VkResult, [2]=retired submit, [3]=reserved zero (initial-signaled not established), [4]=prior-fence ownership unknown. Epoch advances only on successful actual wait; failed waits do not complete captures.
- JOB: [0]=completion token, [1]=publication phase. Only actual publication establishes job.
- SUBMIT: [0]=route (1 unsplit/2 split/3 recovery), [1]=queue, [2]=fence, [3]=VkResult, [4]=image index, [5]=primary, [6]=wait semaphore, [7]=signal semaphore. [8:12]=submit/command/wait/signal counts and wait stage. [13]=1 at actual entry, 2 at return. Entry has no result; the matching return supplies VkResult. Resolve descriptor content before entry and require the successful matching return, never absorb a racing post-entry write.
- PRESENT: [0]=queue, [1]=swapchain, [2]=image index, [3]=VkResult.
- TEXTURE: [0]=action, [1]=full handle, [2]=view, [3:4]=UUID, [5]=version, [6]=lease state.
- PENDING: [0]=set, [1]=reason/current pending state.
- FAULT: [0]=mode, [1]=before view, [2]=after view, [3]=binding, [4]=fire count, [5]=lease state.
- STATIC_DIRTY: [0:1]=UUID, [2]=changed/existed, [3]=typed notification observed, [4]=suppressed. Does not replace OA1 STM records.
- CAPTURE/OUTPUT_WRITER: capture metadata ID and actual writer identities. Main and retained shadow output generations remain separate.
- GAP: [0]=reason, remaining words are available site context. Overflow/missing mapping/cached generation/unfinished capture are unavailable.

The ArmCapture amendment below supersedes the original post-publication request description: capture arms are admitted at real native publication before dispatch. Up to eight output slots retain color plus main/shadow depth at that job's command boundary, before any subsequent overwrite. Capture metadata retains format, extents, offsets, matrices, actual submit/fence completion and last shadow writer. Fetch exports retained bytes only; it must not queue a later readback or silently fall back to desktop capture. Requests too late, format/extent beyond budget, missing ownership, failed submits and unavailable fence completion reject.

Fault scope freezes full material generation, binding, formerly noncurrent safe slot, old and new texture handles/view, UUID/version and selected owner. Live-A lease removes no residency by itself; UUID retirement is a separate real producer operation. A view remains alive through its consuming fences. Exact fault changes only final selected imageView once; logical B/UBO/sampler/layout and all other writes are unchanged. Static-dirty fault affects only the selected push after table/typed notification, not fan output wholesale.

This interface is ready for OA1 source binding. No GPU launch is authorized by this ABI publication. First vertical path, mapping completeness and CPU controls will be reported separately; J7 alpha/receiver and five-channel expansion remain explicit fixture obligations.

## ABI clarification 1 (before connected consumers)

UBO_BYTES data[0] is snapshot ID, data[1] byte offset, data[2] byte count;
data[3:31] holds 232 bytes. A 368-byte snapshot must have exact nonoverlapping
coverage [0,232) and [232,368); missing, overlap or excess bytes rejects.

Read is an all-remaining-records operation: on success total is the complete
stream count and copied count equals total-first. first==total is successful
end-of-stream, copying zero; null output is valid only for zero copied count.
first>total or null total rejects. A short/null nonempty output rejects before
record bytes or total are written. Header is readable after stop even on
overflow; Read rejects overflow before writing anything. Header supplies sizes
for allocation; exporter checks total/dropped counts and never treats partial
streams as complete. Every function validates capacity/schema before output
writes. Capture's required is a sizing output: with a valid completed ID it is
set even for short/null backing storage, but metadata/pixels remain untouched
on that failure. An unknown, late, failed or incomplete ID returns unavailable
without modifying outputs. Capture export also rejects recorder overflow.

Context is per calling OS thread. Context(iteration, externalOrdinal) clears old
job and mutation context before setting the iteration. ClearContext removes all
validity, including quiet/absent iteration. Mutation(lo,hi,version,enqueueOrdinal)
sets only per-call mutation metadata; ordinal=0 clears it. OA1 sets/clears this
around each native table call. One iteration may contain many external records;
each actual drained membership is recorded separately with its STM ordinal.
No common externalOrdinal or latest-version read stands in for the set.
Publication inherits iteration only; mutation metadata is cleared in the job
snapshot. Missing context is emitted with validity cleared, never reused from
a prior completed job.

ArmCapture(iteration,id) must precede the target actual publication. The native
publication hook consumes a matching arm synchronously before dispatch, writes
the real job ID into the retained slot, and emits admission. Calls after that
iteration's publication reject; no RequestCapture(job,id) retroactive fallback.
Up to eight unique arms per session, no replacement/retry/slot overwrite.
Quiescent staging setup remains required before measurement. A publication with
missing iteration validity cannot match an arm. Unsupported depth/job mode is
explicitly rejected; v1's first vertical path requires frames-in-flight 2 and
job depth 2. Other submit routes are recorded if reached, not silently selected.


SelectMaterial registers at most eight full handles/owners while quiescent and
recording is stopped; it does not create material/UUID residency or claim a
Haskell emitter was reached. In this first implementation all reached descriptor
write/bind/draw records are retained, so filtering cannot hide an unselected
wrong provider; selection is advisory lookup metadata only. Pending annotations also retain every reached material; the explicit fault scope independently selects its target.
The scene/time cap must keep each stream within 4096; overflow invalidates it.

PrepareNative is quiescent premeasurement staging allocation. FinishNative joins
already-requested jobs, proves device idle, observes each actual fence and
releases the physical A lease only after the measurement interval. DisposeNative
destroys staging only after successful Finish/export. No helper is called inside
the request-to-first-eligible interval. Export buffers/device allocator overhead
are outside payload arithmetic and inside the owned process/device budget.

## Connected native implementation additions

The fixed structs/version/storage remain unchanged from 129ca3f1. Additive native setup/lease functions and kinds 20–27 are frozen by this source packet; OA1 must use its exact header. Fault(scope) is a one-time release-published immutable scope; it may arm during recording after B's exact handles are known. LeaseTexture(A) is armed before retirement, independently. SelectMaterial alone neither arms a fault nor filters records. A process is one fixture session: no restart/re-arm protocol is claimed.

PIPELINE(22): [0]=bind point,[1]=actual pipeline. VERTEX_BIND(25): [0]=first binding,[1]=count,[2]=element,[3]=actual VkBuffer,[4]=offset. INDEX_BIND(26): [0]=actual VkBuffer,[1]=offset,[2]=index type. These wrappers forward unchanged arguments and emit after the void call returns.

BUFFER_BYTES(23): [0]=full generated BufferHandle,[1]=BufferType,[2]=total bytes,[3]=snapshot,[4]=offset,[5]=count,[6:31]=208 raw bytes. Total is bounded to 16 KiB; absent/zero/oversized buffers produce an explicit gap. BUFFER_MAP(24): [0]=full handle,[1]=actual VkBuffer,[2]=atlas offset,[3]=atlas suballocation,[4]=size,[5]=type. Records occur after actual successful creation with the input pointer still live, inside the existing caller's ownership/lock. Complete snapshot coverage and actual draw full handles are required. Creation before recording or an alternate unobserved creation path is unavailable. A buffer byte match alone does not establish generated-volume provenance: OA1's generated source/mesh registration and TE face must join it. Fallback is rejected.

INDIRECT_BYTES(27) is a CPU snapshot immediately before a final indirect draw: [0]=actual buffer,[1]=byte offset,[2]=stride,[3:5]=20 raw VkDrawIndexedIndirectCommand bytes. The actual call is separately DRAW. GPU culling enabled produces a gap rather than claiming CPU bytes are final GPU-written values. The first fixture requires the existing GPU-culling-disabled route; changing that runtime state to manufacture a pass is not authorized. JOB phase2 carries the actual engine depth in data[2] and GPU culling enable in [3]; config fields alone do not establish either.

DRAW_OWNER emission records identify actual emitter kind, selected face/range, full material/VB/IB handles, model and root localId independently of the later batching record. The checker must join both to actual final vertex/index binds and direct firstInstance or complete indirect command bytes. Generic vkCmdExecuteCommands retains generations but its cached flag is not authoritative for HUD; the selected render-graph cached path supplies that flag explicitly.

The CPU capture model's first result at b95d571e changed fence state but did not emit SLOT_WAIT because a source comment swallowed that call. The later validation correction restores the event and requires both wait records. That earlier model result is preserved and is not relabeled as coverage of the missing event.

No real hooked engine compilation, Vulkan lifetime/format validation, rendered power, asynchronous first-eligible behavior, or total observer-overhead acceptance is established by these CPU controls.
