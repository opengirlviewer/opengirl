# J5/J6 migration: prepared source, no new execution

Parent observer candidate 538828b47b35ddbb953e3586b6e6b22cfa98b15a.
Historical fixture source 638304e4d4f7798209b3fa8e05b2473fa9645a2e,
transfer manifest d6ba3a3b5802c472f2f8fe05ae967dde927e2918d68f0ee6bf0d3546cc5980ac.
Original LF and retained CRLF bytes remain sealed outside this branch.

The fifteen historical workload/capacity rows and production NrReadyFanPolicy
expectations are retained, now explicitly calling the full v2 setter. These are
new executions when run, never reuse of historical results. The test uses the
real engine_nr_ready_fan_owners and imports app/NrReadyFanPolicy unchanged.

New modes are distinct: 11 material-key queue4097, 12 texture-key queue4097,
13 owner-output4097 (capacity4096 and1), 14 reverse-expansion4097, 15
reverse-expansion4096, 16 texture-key queue4096. Modes14/15 each cover all ten
slots. Historical mode10 covers material keys4096; mode7 covers owners4096.
Total prepared saturation rows:40 (15 migrated +25 new), eight checks per row.
Overflow is a conservative visible-set delivery, not a performance improvement.

Ten-slot binding transitions add130 exact-owner rows (13 phases per slot).
Roots A/B share X; A also repeats its texture in another slot. Then A moves to Y,
equal-upserts, removes, restores, and B removes. Literal independent Haskell
owner sets test duplicate suppression, old-edge erasure and new-edge insertion.
UUIDs have eight leading zero bytes and nonzero trailing bytes. The unaffected
third root must never appear. Occlusion mirrors packed MR deliberately; added
channels set their owning extension flags and canonical scalar defaults.

Invalid output/null-total/zero-capacity calls retain work, then the first valid
drain must deliver. A second valid drain must be empty. The adapter bounds n
before peekArray. One initial drain consumes the production pending queue/latch;
the historical repeat-until-zero setup drain is replaced by this finite operation.
Material table entries persist as in the original fixture; unique serial UUIDs
prevent cross-row aliasing. No renderer initialization or window is requested.

Retained downstream fault: --drop-overflow passes returned count as total,
and must make the overflow rows fail while exact-boundary rows retain behavior.
Prepared native fault: substitute the clearcoat (null for pure transmission)
pointer for transmission in only the production reverse-insertion list. The
ten-slot binding slot8 B-owner notification must fail; duplicate A may still be
found through its emissive reference. This is a reverse-index fault, not a GPU
descriptor fault. Neither fault has been executed in this unit.

The validation DLL target includes saturation_fixture.cpp. A future standalone
wrapper may instead link the exact same-source engine import after ON1 binds its
DLL/import/dependencies. Never use an old fixture/engine binary. No compilation,
link, GPU or performance result is claimed here. J3/J7/J8 powered gates stay open.
