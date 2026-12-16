# Reader source continuation
Preserve d012. Carry actual tracked reader access/stages into the next barrier before clearing state; pending writer scope remains intact. No metadata growth.
Controls use exact real methods with an explicit ordered, separate-pass schedule, fake Vulkan/resolver and imported image setup. Old d012 source slice reproduces missing compute; corrected color2/read5/write2, read layout changes, transfer-source/write, repeated reads, isolation and reset are checked.
Prior same-pass read/write control was segmentation-only, not legal feedback evidence. Strict checker source predicates remain unchanged. No GPU, load or historical full replay.
