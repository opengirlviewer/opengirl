# Forward depth retention / private prelude640

Successor of 30a00ec7; seq171. Only initForwardRenderPass depth store changes DONT_CARE to STORE. LOAD, stencil operations, layouts, legacy CLEAR pass, shaders and capture schedule are unchanged. Later capture requires valid depth; normal177 remains rejected because its recorded store was DONT_CARE. The depth clear/load/store control is a source-bound synthetic execution envelope, not an altered retained trace.

Private capacity is 640 immutable 392-byte entries. Actual prelude storage 251944 bytes (+12544); object/history storage 249712; combined 501656 <=524288. Prelude half budget remains262144. Existing pipeline-state extra98304, tables, 16384 streams and captures unchanged. Projection601+3*6=619 leaves21 entries, not proof of runtime fit. Saturation/unready entries remain failures.

App public header/config/record/API sizes are unchanged. No app call/allocation change is required for this private prelude capacity. The delivered checker census AND mandatory history-completion gate require640/251944/501656; old608 metadata rejects. Exporter stream/capture allocations are unchanged.

Current legacy helper storage assertions are updated without rerunning those historical suites. The new focused actual-helper exercises619,640,641, export/re-export, byte preservation and incomplete entry rejection with fake Vulkan/model sink. No provider load/GPU acceptance.
