# Final-input consumer join extension1

Scope: isolated validation descendant of26b04bcb, accepted9019/49bfc6c2 and OA1's fixed2af3 build unchanged. Existing44 helper controls at ec0fd844 remain a separate result. This unit adds actual scene-buffer descriptor observations and a joined offline checker. No real provider rebuild or GPU execution has occurred.

## Actual source route

DeferredRenderer::allocateSceneDescriptorSet constructs12 VkWriteDescriptorSet values and calls vkUpdateDescriptorSets after successful allocation. At that exact call the validation wrapper forwards the identical device/count/pointer/zero-copy arguments, then retains the returned call's scene binding0 VkDescriptorBufferInfo and light binding5 info. No caller-side proposal substitutes for those values.

VulkanEngine initialization calls this once per existing scene slot with sceneUBOForFrame(i) and lightSSBOForFrame(i). Scene0 descriptor typeUNIFORM_BUFFER6, offset0, range832; light5 typeSTORAGE_BUFFER7, offset0, range12304. The helper rejects count/array/extension/type/range/offset/identity mismatches instead of interpreting unsupported layouts. The other ten writes forward unchanged; no image descriptor evidence is inferred from this helper.

The source audit binds these buffer consumers:
- gbuffer.vert: set0/binding0 SceneUBO, used for geometry transforms.
- forward.frag: set0/binding0 SceneUBO and set0/binding5 LightBuffer for the lit route.
- lighting.frag: the same set0/bindings0/5. Its set1/binding5 is the clearcoat G-buffer IMAGE, not the light buffer.
- vk_engine.cpp binds _sceneDescSet[_currentFrame] at set0 for gbuffer, lighting and forward. Generic actual jr::vkBind records command generation/layout/set arguments and now a scene-set use reference for graphics set0. The existing successful submission entry/return, cached secondary execution and capture/fence records remain the downstream ownership evidence.

Scope invariant: selected scene bindings0/5 are initialized by that allocator and not rewritten by the selected runtime routes. Other scene-set updates in vk_engine concern shadow binding1 and XMAT bindings13..15; IBL updates concern image bindings2..4. Hot set destruction/recreation or an unobserved writer is unavailable unless its exact source/generation is separately bound. An immutable registry is not a universal Vulkan descriptor tracker.

## New records and startup identity

32 immutable SceneSet entries; each has release/acquire publication state and an atomic per-epoch emission marker. Entries never recycle. Before-Start descriptor writes have a process-local creation/write generation independent of reset event ordinals. First observed bind emits the retained definition; every actual graphics set0 bind emits a use, even for cached/unchanged descriptors. The definition's delayed emission is not a claim that initialization happened during that frame.

Kind35 SCENE_DESCRIPTOR, data:
0 schema1;1 actualVkDescriptorSet;2 immutable allocation/write generation;
3 device;4 epoch at original write observation;5 supported/complete flag;
6 sceneVkBuffer;7 sceneOffset;8 sceneRange;9 sceneType;10 sceneBinding;11 sceneArrayElement;
12 lightVkBuffer;13 lightOffset;14 lightRange;15 lightType;16 lightBinding;17 lightArrayElement;
18 actual writeCount;19 recording-active at original write;20..31 zero.
This follows the actual void Vulkan update call returning. It does not claim a VkResult exists.

Kind36 SCENE_DESCRIPTOR_USE:
0 schema1;1 actual set;2 retained generation or0;3 classified-complete flag;
4 actual pipeline layout;5..31 zero. Common command/generation names the actual bind's recording owner. Set index is0 by this hook's admission condition.
Unregistered postprocess set0 is explicitly classed0. It is not mislabelled as SceneUBO; a selected draw requiring scene/light fails when classed0. Registry saturation produces gap50 when recording, and unknown use when the unregistered set is later bound. Unsupported scene definition produces gap51. Older valid generations do not rescue a newer unsupported generation for the same handle.

No new producer/renderer lock/wait. Each creator reserves an entry via finite CAS search, fills private fields, then publishes immutable words. Readers never read state1 entries. Source-selected set initialization is serialized by existing renderer setup; this CPU unit does not establish arbitrary concurrent destruction/reallocation correctness. Original input caches still use a nonwaiting per-slot guard and retain one INPUT_WRITE per actual write. The existing forced contention44-check result is preserved; no hidden retry occurs.

## Joined checker and controls

joint_input_consumer_check.py takes selected draw obligations from the independent world/root/pipeline checker. It must not invent those obligations from an arbitrary draw merely because a buffer is present. It validates complete input payloads, descriptor tuples, actual set0 bind/use, command begin/end/generation, successful submit entry/return, and matching last actual write's job/slot. It recursively replays observed cached secondary command programs without inheriting missing parent state.

For each requested scene/light role, resolve the actually consumed buffer, then select its last INPUT_WRITE before submission. Require the actual submission job and slot, preserving byte-equal write identity. Thus stale-owner, wrong-buffer, late/incomplete payload, wrong descriptor generation, dynamic offset, failed submit, unknown command or missing cached program cannot satisfy the join. The existing capture checker must still prove GPU fence completion/output ownership. This checker alone proves neither shader execution nor selected roots nor pixels.

22 new compiled helper checks at c4e025f5 exercise the actual helper code with explicit fake Vulkan and a bounded model recorder sink. The retained old44-check main is not run again. Its body is included as an unused renamed function and produces a retained -Wreturn-type warning; it is neither a called path nor in the provider target.
20 checker controls consume actual helper records inside an explicitly synthetic command/submission envelope. They include positive late-shadow-patch/equal-owner joins, wrong buffers/ranges/generations/owners/slots, missing bytes/commands/submit return, and cached-secondary presence/absence. These are CPU/model results, not real Vulkan submissions.

Run result: D:/oa2-runs/joint-input-consumer-cpu-20260907/fresh/result.json.
Frozen input b28fa845; one session6.281s; compile5.704s, helper0.250s, checker0.265s; peak owned job98,906,112 bytes. Limits4GiB/global300s/compile120s/test30s with inherited audited independent termination before preflight and explicit stdio. No unexpected failure, retry or provider load.

## Storage and occupancy

Measured fixed observer state111,264 bytes = original pipelines36,864 + input caches65,696 + scene registry8,704. The unchanged131,072 compile-time cap now includes all three arrays; existing named native upper319,946,752 remains valid. The separate proposed AtlasRoute snapshot cache is not implemented here and remains an additional prospective16KiB allowance in the atlas plan.

A first consumed scene-set generation adds one kind35 to the consuming thread per epoch. EVERY graphics set0 bind adds one kind36 on its actual recording thread, including unclassified postprocess. Active scene initialization adds its definition even if already recorded; overflow never deduplicates these identities away. Original actual binds, writes, scene/light references and submissions are not removed. Count these extra rows alongside startup, cached programs and final STM export; no new thread gets credited with a separate allowance.

The old2206/1374 atlas foreground examples remain conditional. No complete per-thread runtime fit or fixed app lighting is established. Native build runner/input freeze is preparation only and requires an explicit provider-build GO. All shipping, tail-performance and integration holds remain.
