# Main-TU lighting draw observation

Successor of64c. Under JOINT_NATIVE_RECORDER only, vkCmdDraw aliases existing jr::inputDraw beside viewport/scissor wrappers. The main TU has one nonindexed call: lighting pass vkCmdDraw(cmd,3,1,0,0). inputDraw forwards Vulkan exactly once before optional recording. No pipeline/shader/light/scene/framebuffer/timing settings change.

One additional kind34 record per reached lighting command recording, not per cached execution. Existing command generation/job/pass provenance applies. Disabled recorder forwards without emission; unknown generation emits existing gap45. No schema/API/table/prelude/stream/capture or static-store increase. Private640/16384 remains. Future fit remains unproved.

Nine actual-wrapper fake-Vulkan/model-context controls cover pass4, valid zero job, argument forwarding, disabled and unknown-generation behavior. Real TU object symbol audit must show inputDraw reference and no direct vkCmdDraw import; exact single source call is bound. This is not GPU execution proof.
