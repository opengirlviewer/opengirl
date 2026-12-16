// ===========================================================================
// TAM INC-2b — THE ADMISSION CLAMP.
// ===========================================================================
// _ADMISSION_DESIGN_2026-08-04.md sec 2.1 hook H1, sec 4 "TAM INC-2b".
//
// ONE decision: at what discard level may a texture ENTER VRAM?
//
// Today Haskell answers that once, at fetch time, from a distance ladder
// (`computeDiscardLevel`) plus a VRAM-pressure boost, and the answer is never
// revisited except by the re-fit pass — which until 2026-08-04 (INC-2d) could
// not SEE 87% of the resident set, because it had no distance key for it. The
// measured consequence is on the [TAM-CENSUS] line: at settled, 0.895 of
// measurable resident BYTES sit at a discard level SHARPER than the screen can
// resolve, and 628 of 768 textures inside 24 m are 2+ levels over-sharp.
//
// The clamp says: do not admit a texture SHARPER than its own screen-space
// floor, less one level of headroom.
//
//     admitFloor = clamp(screenFloorLevel - HEADROOM, 0, 4)
//     effective  = max(requested, admitFloor)      // larger discard = coarser
//
// WHY HEADROOM = 1 IS NOT AN ARBITRARY KNOB. The shipped residency loop already
// targets exactly this level: `refitTargetOn` (TextureCache.hs:4085) computes
// `screenTarget = clamp(screenFloor - vramBufferSteps, 0, 4)` and
// `vramBufferSteps` defaults to 1. So HEADROOM=1 admits each texture at the
// level the viewer's OWN demote/sharpen policy would converge it to — which is
// what makes this increment structurally incapable of fighting the sharpen
// side. Sharpen enqueues only on `target < curDiscard`; a freshly-clamped
// texture has `target == curDiscard`, so it is not a candidate. Raising
// HEADROOM above `vramBufferSteps` would break that and invite oscillation.
//
// WHY THE POLICY IS HERE AND NOT IN HASKELL, given that Haskell computes the
// floor. Three reasons, in order of weight:
//   1. The BC7 decoded-cache lookup (`tam::lookup`, j2c_decode.cpp) is keyed
//      (uuid, discardLevel) and lives on the pool worker. The clamp must be
//      applied to `job.discardLevel` BEFORE that lookup, or a warm cache serves
//      a sharper blob than admission allowed — hook H2 in the design table.
//      Clamping at Job construction covers the lookup, the nvJPEG2000
//      `numResLevels`, the OpenJPEG `cp_reduce`, the BC7 encode input and the
//      VkImage extent in one stroke, because all five read that one field.
//   2. The standing directive: policy on the hot path / big-memory path is C++.
//   3. INC-2c re-scores RESIDENT textures continuously and has no Haskell call
//      to hang off. It needs this function to already exist here.
//
// WHAT CROSSES THE BOUNDARY: exactly one new `int32_t screenFloorLevel` on
// `renderer_j2c_submit`. That is the design's scope tripwire (sec 2.2) — a
// second field or a second Haskell edit means INC-2b has left scope and splits.
// Class weights (_W_AVATAR/_W_STRUCTURE/_W_TERRAIN) are deliberately NOT
// implemented: they need the class enum, which sec 2.2 does not let cross the
// boundary until INC-2c widens the visible-texture stamp. Shipping them as
// inert env knobs would be dead flags, so they are absent, not stubbed.
//
// SENTINEL: screenFloorLevel < 0 means "no honest floor for this texture" and
// NEVER clamps. Haskell sends -1 for a self-baked or HUD-pinned texture (both
// are force-full-MIP by shipped policy and must stay that way), and for any
// texture whose radius / distance / native dimension is unknown — precisely the
// degenerate inputs on which `screenFloorDiscard` returns its conservative 0.
// A floor of 0 and "no floor" are different facts and are wired differently:
// collapsing them would make an unmeasurable texture look correctly-sized,
// which is the misreading the census was built to prevent.
#pragma once

#include <cstdint>

namespace tam {

// The clamp. Pure apart from its counters; safe to call from any thread.
// `requested` is Haskell's discard level, echoed not recomputed.
// Returns the level the texture may actually be admitted at.
int32_t admitFloor(int32_t requested, int32_t screenFloorLevel);

// Witness. Any out-pointer may be null.
//   considered  — submits that carried an honest floor (screenFloorLevel >= 0)
//   clamped     — of those, how many the clamp actually made coarser
//   levelsSaved — sum of (effective - requested) over the clamped ones
//   skipped     — submits with no honest floor (sentinel), never clamped
void admitStats(uint64_t* considered, uint64_t* clamped,
                uint64_t* levelsSaved, uint64_t* skipped);

// True when OPENGIRL_TAM_ADMIT != "0". Ships default-ON (opt-OUT).
bool admitEnabled();

}  // namespace tam
