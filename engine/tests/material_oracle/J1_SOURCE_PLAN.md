# Focused J1 source backlog, separate from baseline e7

This is preparation only: no new compiler, link, Haskell test, native fixture,
GPU or performance run. Baseline e7e1e458998c276fc6e26a69dfcfbbc94403928e
remains the provider/consumer source assigned to OA1. It has a dedicated clean
worktree D:/oa2_worktrees/joint-pbr-e7-consumer-baseline-20260906.
Both baseline GHC command records explicitly add -package-env=- while retaining
-no-user-package-db, exact base/containers unit IDs and fresh outputs.

## New controls

MaterialOracleV2Probe reads five fixed local JSON assets, runs the actual
parseGLTFJSONDetailed parser, sends GMEUpsert through unchanged
MaterialOracleEventAdapter and production Renderer.FFI, and observes complete
75/14 tables plus a separate160-byte ten-slot UUID table. It removes each
material through GMERemove and checks absence without writes. No HTTP/cache
worker or Renderer_Init call is used.

Rows0..3 are lit clearcoat+transmission+volume with non-default scalar values;
row4 is a separate unlit material with omitted extension defaults. Masks are
1023,256,512,768,1 respectively. Tail-only rows distinguish bit8 from bit9;
all-ten row distinguishes transforms and samplers for every added channel.
MR/occlusion deliberately share UUID, transform and sampler for coherent packing;
this pair is not a discriminator for swapping those two UUIDs. JSON uses valid
core emissive factors .25/.5/1 and strength8; expected effective RGB2/4/8.
This fixture does not claim real cache-delivery timing, texture residency or
rendered behavior. Independent literal goldens retain exact representable floats,
so transport comparisons use exact equality (no visual tolerance).

oracle_uuids_v2 returns160 bytes in ten-channel order with schema2, byte capacity,
wrong-schema/short/null checks before lookup/write, and zero/untouched on absence.
The Haskell caller bounds count before reading and tests capacities0..159,
wrong schemas, null pointers and canaries. UUID identities have eight zero prefix
bytes and distinct nonzero suffix bytes. This is semantic table identity, not
packed GPU descriptor identity.

MaterialOracleReaderControls exercises the SAME readBoundedWith implementation
used by all three drivers. Only metadata/writer providers are injected.
Both75/14 paths check wrong schema/count before writer, negative/short/oversize
return counts, zero-as-absence and exact full records. Metadata rejection must
leave a writer call counter at zero. Real callers still pass the same native
functions. Controlled metadata faults are not claimed as real DLL failures.

MaterialOracleStorableProbe imports the actual production Renderer.Types
Storable instance, pokes392-byte aligned guarded inputs, and sends that pointer
to a C-ABI member-reading export. Separate outputs are five Word64 handles,
35 floats (ten scalars +five transforms in C offset/scale/rotation order), and
18 bytes (flags/samplers). All five64-bit handles exceed2^53, so float transport
cannot silently pass. Fifteen patterns (all-zero, all-one, thirteen walking-one)
distinguish all added boolean fields; five distinct sampler bytes and independent
literal scalar/transform goldens distinguish order. Input/output canaries,
three undersized output capacities, no-input-write and actual peek/poke
roundtrip controls are included. Raw boolean combinations test memory transport;
they do not assert valid rendered material feature combinations. This validates
Haskell poke against C member access when run; the roundtrip alone is not an
independent C-to-Haskell initialization witness.

## Provider and dependency boundaries

The new j1_observers.inc exports oracle_uuids_v2 and oracle_added_storable_v1.
These symbols intentionally do not exist in e7. Do not substitute this descendant
for OA1's currently assigned baseline build or silently link these probes to e7.
A later reviewed new validation provider must bind this source and all actual
TUs/defines/dependencies. Existing material-oracle target includes the file via
oracle.cpp; shipping source and flags are unchanged.

Reader controls use base plus the observer linkage required by MaterialOracleTable.
Storable adds production Renderer.Types, bytestring and linear closure with
-XPatternSynonyms. Full-v2 adds real GLTFMaterialCache, EventAdapter, Renderer.FFI
and their HTTP/Aeson/UUID/UI/mesh-buffer transitive dependencies. These are
distinct source closures, not the reviewed baseline base/containers-only pair.
No old full library/archive can satisfy them by relabeling. Exact package/archive
binding must be completed before execution, under -package-env=-.

## Ordered next step and gates

Review this separate source delta and source/input audit. Keep the baseline e7
FFI/headless consumers first once ON1 transfers its sealed provider. Then bind
the new J1 provider/consumer closures and a finite normal/fault plan before any
execution. Prepared fault patches target UUID tail swap, metadata rejection
bypass and Storable transmission-factor poke offset; they are unapplied.

No J1 end-to-end/GPU acceptance follows from source preparation or the earlier
263-check CPU serializer result. J3/J7/J8 powered witnesses, shipping integration,
master/deployment and tail-performance holds remain. No Firestorm inspection or
derivation. Prior45-to75 observer correction and all old evidence remain intact.
