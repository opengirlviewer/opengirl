# SSAO closure: renderer-operand decision boundary

The complete provider/checker milestone is unfinished. No provider build/load or GPU run has been performed for this successor.

## Concrete source contract

On preserved native2896 and this observer descendant, vk_engine.cpp's `ssao` graph pass requests `DEPTH_STENCIL_READ_ONLY_OPTIMAL` (4) for depthHandle and passes `_swapchain.depthImageView()` to both SSAO/blur. render_graph.cpp forwards requiredLayout to the actual barrier. `SSAOSystem::updateDescriptorSets` advertises `SHADER_READ_ONLY_OPTIMAL` (5) in both imageInfos[0] and blurInfos[1]. Both compiled shader sources statically sample those depth bindings. No intervening depth transition exists inside these SSAO methods. SSAO render-pass attachments are separate R8 AO images, not that depth image.

Vulkan v1.4.350 resources.adoc, Image Layout Matching Rules (5657 onward), requires exact layout matching except the named single-aspect depth/stencil combinations; 4 and 5 are not such a pair. Installed validusage.json VUID-vkCmdDraw-imageLayout-00344 binds descriptor access to those rules. This is a source-supported mismatch, not a newly observed SSAO descriptor/GPU error: lighting181 lacks those native observations.

The frozen five-case CPU control asserts the exact source operands and preserves strict require_sample. 4-versus-5 rejects; counterfactual matching4 and matching5 pass; missing content or shader visibility still reject. No old full trace was rerun.

## Smallest reviewable correction, not applied

`proposed-depth-layout.patch` changes only the two depth descriptor imageLayout assignments to DEPTH_STENCIL_READ_ONLY_OPTIMAL. Graph layouts, shader bodies, settings, schedules, normal/noise/raw-AO descriptors and all capture guards stay as currently pinned. This is an actual renderer operand change. ON1-RESOURCE-DECISION explicitly disallows SSAO/framebuffer behavior changes in the recorder unit, so a coordinator scope decision is needed before applying it.

The AO/blur external render-pass dependency scopes remain a separate required audit. Their final layout alone will not be accepted as fragment-read visibility. No synchronization repair or relaxed predicate is proposed here; the two-line depth correction alone does not claim complete closure.

## Banked partial implementation and controls

Native: fixed2048 objects/768 prelude/1MiB ceiling; four indexed schema4/subtype33 mask pages plus terminal chain, role5 initialization scope, actual64-byte noise bytes, and SSAO pass/descriptor/pipeline/push/draw hooks. Exact compiled helper accounting: object470896 + prelude302120 =773016 bytes. Additional masks use512 bytes on the exporter stack (256 more than old masks), not another fixed store. Streams/captures/public ABI unchanged by source.

The actual-helper run completed in5.859s under4GiB/300s; peak325849088 bytes. It covers IDs1024/1025/2048,2049 rejection, failed page emission, epoch crossing, prelude768/769, actual inline noise bytes/digest, and modeled1133objects/646prelude/435 distinct descriptor writes. Its4204 assertions include repeated allocation assertions, not4204 independent scenarios. The follow-on18 page controls pass, including upper-half missing/duplicate/wrong/epoch/final-chain/old-variant cases. These do not complete all required history/concurrency/SSAO controls.

Checker work is explicitly incomplete and not for OA1 runtime selection: current capacity and indexed-history gate, R8 typed-format coverage preparation, exact baseline SSAO shader identities, noise-copy qualification, and an unconnected typed SSAO push/input module. The actual output-chain SSAO dispatch, per-submit descriptor lifetime, render-pass dependency replay and full upstream joins still need completion and controls. Existing strict output-chain fallback handling has not been replaced. No claim that the successor accepts a normal trace.

The original failed mechanical edit script is preserved; it stopped on a source-pattern assertion before changing ssao_system.cpp. A separate script applied the actual VK_CHECK form. No failed compiler or runtime attempt occurred in these three new controls.

Next action after coordinator decision: apply only an authorized operand correction (if granted), finish the complete observer/checker and controls including synchronization boundaries, then freeze/build/audit the affected provider under existing8GiB/12GiB-free/1200s/O2/parallel2/LLD20-serial bounds. Do not replay completed controls or start GPU work.
