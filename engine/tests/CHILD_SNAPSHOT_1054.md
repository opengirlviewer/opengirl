# Static child PBR snapshot correction (opt-in)

The former admission helper fetched a current parent and child after model resolution but compared only the child's transform fields. Real scene-registry controls reproduce stale material acceptance after a material-only insert/GLTF override, and acceptance against a replacement parent while the earlier resolved matrix differs. These controls do not establish the frequency of the race in a rendered run. Cascade delete already removes the child.

The consumer now stamps content and transform generations before its object-source fetch, copies child+parent together through the existing shared-lock batch API, compares the complete source object, and composes the admitted one-hop model from those exact copied records. Both emitters recheck the snapshot generations before selecting PBR. A material-only update invalidates the content stamp even when the transform stamp is unchanged. No registry/API/library changes; the default-off stationary one-hop scope is unchanged.

An old stamp cannot certify a replacement parent. A fresh registry snapshot can observe the new parent UUID attached by the registry's current local-ID relation; this is not a claim to recover historical wire parent UUIDs that were never recorded in that relation. Attachment/dynamic/multi-hop expansion remains unsupported.

The global stamp can conservatively reject admission during unrelated concurrent scene updates. No retry/wait was introduced. Material table readiness and renderer-owned mutation barriers retain their existing behavior. CPU emission is not a GPU submission or completed-present proof.

Controls use the actual retained material-oracle registry and scene_resolve_transforms, not a substitute registry: initial snapshot, material-only transform equality, stale/fresh material and override copies, TE content-only invalidation, parent replacement and model change, terse parent update, reparent, cascade deletion, child recreation/ID reuse and scene clear. See the separately sealed baseline and corrected CPU packet for actual provider and process bounds.
