# Joint observer schema 2 (validation only)

This overlay is based on shipping6b60c17e. It is source preparation; no new C++/Haskell compilation or powered execution has occurred.

Correction: a44's old observer writes45 floats, not75. PbrCoreMaterial preserves its5-channel core arrays and appends separate3-channel clearcoat and2-channel transmission/volume arrays. The former observer only visits the core arrays. The earlier claim that it already overflows45-float allocations is withdrawn; no such overflow was demonstrated. Schema2 deliberately expands observation.

## Record contracts

Schema/version2 uses32-bit floats. Capacity is expressed in float elements, not bytes. Field names/order in table_contract.h and MaterialOracleTable.hs determine required counts; table-schema.json records their source-checked agreement.

- Core record:14 named original scalars; ten5-float transforms in base/normal/MR/occlusion/emissive/clearcoat/clearcoat-roughness/clearcoat-normal/transmission/thickness order; one reconstructed10-bit transform mask; ten sampler codes. Required capacity14+10*5+1+10=75. Mask is at64; samplers start65.
- Extension record:14 named fields: unlit,clearcoat,transmission,volume,clearcoatFactor,clearcoatRoughnessFactor,clearcoatNormalScale,transmissionFactor,thicknessFactor,attenuationDistance,attenuationR,attenuationG,attenuationB,IOR. This is a separate bounded table, not appended secretly to the75 record. Positive infinity remains positive infinity in the float payload.
- Successful calls return the exact record count. Absent material returns0 and writes nothing. Wrong schema returns-1; undersized capacity-2; null output or UUID-3. Schema, capacity and pointer checks occur before table lookup/writes. Rejection never writes a partial record.
- The old unbounded oracle_table symbol is removed from the validation overlay. oracle_table_v2 and oracle_extensions_v2 take UUID/schema/output/capacity. Metadata functions expose schema and both counts.
- All three Haskell drivers call the same MaterialOracleTable reader. It compares native schema/count metadata before allocation, passes its derived allocation capacity, and only peeks after0 or the exact successful count. A mismatched/negative count fails before peeking.

The75/14 observer records are NOT the392-byte MaterialParams or368-byte UBO. abi_layout_contract.h separately binds MaterialParams/MaterialParams_C size/alignment and added field offsets to the unchanged Haskell Storable layout; it also checks the UBO prefix/carrier offsets. It is included in the validation native target only. Fresh compilation/reflection remains required.

## Migrated consumers

MaterialOracleEventAdapter's complete body equals the early joint OpenGirl consumer modulo indentation. All ten UUIDs, extension scalars/flags, ten transforms/samplers and16-bit mask traverse the existing production v2 FFI. population_witness uses the v2 call with21/50/10 arrays and canonical omitted-extension defaults.

All three retained drivers check the named extension table against omitted-extension defaults for their existing legacy cases. Native serialization controls use ten pairwise-distinct scalar values and sixteen independently enumerated boolean patterns; these raw serializer values do not assert validity of combined material feature settings. The driver retains direct float comparison of+infinity; first-frame JSON records use explicit float text to avoid silently encoding infinity as null.

The copied41-case corpus has explicit table_schema2 and75 complete expected fields, retaining the original14 scalar expectations and frozen transform/sampler values. material_oracle_migrate_corpus.py refuses existing output, validates each material hash, and only changes cases.json plus its migration record. Material/texture/GLB bytes are unchanged. Older case files lack the schema marker and are rejected rather than silently prefix-compared. The fresh generator uses the same independent expectation schema.

## Retained rejection controls, not yet executed

table_contract_test.cpp is a standalone CPU-only target under table_contract_test/CMakeLists.txt, without renderer/Vulkan initialization or linkage. It tests capacities0–74 and0–13, wrong versions, null pointers, exact/excess capacity, surrounding canaries and independent75/14-field golden arrays. The full backing storage makes the proposed capacity-guard-bypass fault fail deterministically without making the test invoke out-of-bounds C++ behavior.

MaterialOracleTableContractProbe.hs prepares tests of the real exported functions and the successful shared-reader path without Renderer_Init. It does not yet exercise rejected metadata, unexpected writer counts or absent-material handling through the shared reader. It seeds the existing native population fixture, verifies core/extension defaults, then exercises all short capacities, wrong versions, exact capacity and null UUID/output. It requires a newly compiled validation DLL and complete dependency bindings. It is not a substitute for GPU J1–J8 controls.

The separate one-edit capacity-guard-bypass.patch disables only the capacity rejection. Apply it solely to an isolated fault copy, bind both header hashes, then require the identical normal test to fail. It has not been applied or executed. Normal and fault test outputs must be retained after later authorized execution.

## Next compiled/powered gate

1. Freeze a fresh bounded build/test runner. Build the tiny standalone contract test first with normal-O2, then its isolated guard fault. Preserve failures; no escalation from a failure.
2. Compile the actual native observer (which includes ABI assertions), the transport probe and all three Haskell driver modules against the exact joint library/source inputs. Existing a44-O1 core/O2 viewer recipes and package IDs are historical references, not authority to reuse their archive or binaries. The new MaterialOracleTable module is found through the existing-itools source root.
3. Rebind full shipping engine/shaders/library/apps and validation artifacts/dependencies separately. Test SPIR-V offsets/bindings against the newly built shipping output. Observe full v2 UUID/packed-descriptor identity separately:75/14 serialization alone does not close J1.
4. Execute only a reviewed focused J1–J8 plan. No old result counts apply. J3 factor/normal twins, live five-channel retirement/restoration and downstream descriptor fault remain unpowered; main unlit coverage and shadow carrier still need J7 powered witnesses. J5/J6 retained source has arrived; HEADLESS_J5_J6.md describes its separate unexecuted v2 migration.

No shipping change, master/deployment/performance run or Firestorm source inspection/derivation is part of this overlay.
