#include "../opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "scene_object_manager.h"
#include "head_detail_admission.h"

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <map>
#include <vector>

static CSceneObject object(uint32_t lid, uint8_t uuidTag, uint8_t pcode,
                           uint32_t parent, bool mesh) {
    CSceneObject o{};
    o.localId = lid;
    o.fullId[0] = uuidTag;
    o.fullId[15] = static_cast<uint8_t>(uuidTag ^ 0xA5u);
    o.pcode = pcode;
    o.parentId = parent;
    o.state = parent ? 1u : 0u;
    o.scaleX = o.scaleY = o.scaleZ = 1.0f;
    o.rotW = 1.0f;
    o.hasMeshID = mesh ? 1u : 0u;
    if (mesh) {
        o.meshID[0] = static_cast<uint8_t>(uuidTag + 0x40u);
        o.meshID[15] = static_cast<uint8_t>(uuidTag + 0x20u);
    }
    return o;
}

static bool require(bool ok, const char* what) {
    if (ok) return true;
    std::fprintf(stderr, "[M44A-FIXTURE] FAIL %s\n", what);
    return false;
}

static bool envEnabled(const char* name) {
    const char* e = og_getenv(name);
    return !(e && (std::strcmp(e, "0") == 0
                || std::strcmp(e, "false") == 0));
}

static uint32_t systemDrawn(bool featureOn, bool currentHead,
                            bool shelteredHead) {
    return headDetailShouldSuppress(featureOn,
                                    /*systemHeadDetail=*/true,
                                    /*m28Donor=*/false,
                                    currentHead, shelteredHead) ? 0u : 1u;
}

static CPartAdmissionCensus census() {
    CPartAdmissionCensus c{};
    if (!scene_part_shelter_census(&c)) {
        std::fprintf(stderr, "[M44A-FIXTURE] FAIL census absent\n");
        std::exit(2);
    }
    return c;
}

static void insertReadyPart(uint32_t lid, uint8_t tag, uint32_t parent,
                            bool mesh = true) {
    CSceneObject p = object(lid, tag, 9, parent, mesh);
    scene_insert(&p);
    /* The production caller reaches this only after its retained graph range is
     * material-ready.  The fixture injects that exact postcondition directly. */
    scene_part_shelter_admit(lid);
}

static int classicFixture() {
    bool ok = true;
    const bool featureOn = envEnabled("OPENGIRL_SYSTEM_BAKE_SUPPRESS");
    const uint8_t owner[16] = { 9, 0, 0, 0, 0, 0, 0, 0,
                                0, 0, 0, 0, 0, 0, 0, 0xAC };
    CSceneObject body = object(500, 9, 47, 0, false);
    CSceneObject detail = object(501, 31, 9, 500, true);
    scene_insert(&body);
    scene_insert(&detail);
    ok &= require(scene_part_shelter_refresh(owner, 500) == 1,
                  "classic source closure");
    ok &= require(scene_part_shelter_arm(owner) == 1, "classic arm");
    scene_clear();
    body = object(600, 9, 47, 0, false);
    scene_insert(&body);
    const bool shelteredHead = scene_part_shelter_has_mesh_head(600) != 0;
    uint32_t drawn = 0;
    for (uint32_t frame = 0; frame < 3; ++frame)
        drawn += systemDrawn(featureOn, false, shelteredHead);
    ok &= require(!shelteredHead, "classic outfit has no mesh-head provenance");
    ok &= require(drawn == 3, "classic system detail renders as today");
    std::printf("[M44D-CLASSIC] system-drawn=%u expected=3 PASS=%u\n",
                drawn, ok ? 1u : 0u);
    return ok ? 0 : 1;
}

static int hudFixture() {
    bool ok = true;
    auto body = object(1000, 71, 47, 0, false);
    auto root = object(1001, 72, 9, 1000, false);
    auto button = object(1002, 73, 9, 1001, false);
    auto nested = object(1003, 74, 9, 1002, true);
    auto world = object(1004, 75, 9, 1000, true);
    root.state = 0xF1; // attachment 31, nibble-swapped wire State
    button.state = nested.state = 0; // descendants inherit HUD membership
    button.faceCount = button.texIdCount = 1;
    button.faceData[0].colorG = button.faceData[0].colorA = 1;
    button.faceData[0].scaleS = button.faceData[0].scaleT = 1;
    button.textureIDs[0][0] = 88;
    scene_insert(&body); scene_insert(&root); scene_insert(&button);
    scene_insert(&nested); scene_insert(&world);

    std::vector<CSceneObject> rows(64);
    std::vector<uint8_t> kinds(64);
    std::vector<uint32_t> removed(64);
    std::map<uint32_t, CSceneObject> view;
    auto snapshot = [&]() {
        const uint32_t hud[] = {root.localId, button.localId, nested.localId};
        CSceneSnapMeta meta{};
        const bool advanced = scene_snapshot_advance(0,0,0,100,0,1,hud,3,
            rows.data(), kinds.data(), 64, removed.data(), 64, nullptr,0,&meta) != 0;
        ok &= require(advanced && meta.mode != 6, "HUD snapshot advances");
        if (meta.replaceAll) view.clear();
        for (uint32_t i=0; i<meta.nRemoved; ++i) view.erase(removed[i]);
        for (uint32_t i=0; i<meta.nRows; ++i) view[rows[i].localId]=rows[i];
    };
    auto copies = [&](const CSceneObject& o) {
        unsigned n=0;
        for (const auto& kv : view)
            n += std::memcmp(kv.second.fullId,o.fullId,16)==0;
        return n;
    };
    auto restore = [&](const CSceneObject& o, const CSceneObject& parent) {
        auto cached = o;
        cached.localId += 0xFFE00000u;
        cached.parentId = 42; // deliberately stale: production resolves UUID
        const auto existing = scene_find_by_uuid(o.fullId);
        const auto inserted = scene_restore_cached_attachment(&cached, parent.fullId);
        ok &= require(existing == 0 || inserted == 0,
                      "existing identity never reported as a new synthetic");
        return scene_find_by_uuid(o.fullId);
    };
    snapshot();
    for (unsigned tp=0; tp<4; ++tp) {
        if (tp != 0) {
            ok &= require(scene_part_shelter_refresh(body.fullId,body.localId)==4,
                          "HUD and world source closure");
            ok &= require(scene_part_shelter_arm(body.fullId)==4, "HUD shelter armed");
            scene_clear(); snapshot();
            body.localId+=100; root.localId+=100; button.localId+=100;
            nested.localId+=100; world.localId+=100;
            root.parentId=world.parentId=body.localId;
            button.parentId=root.localId; nested.parentId=button.localId;
            if (tp==3) { // destination children can precede the avatar
                scene_insert(&nested); scene_insert(&button); scene_insert(&root);
                scene_insert(&body);
            } else {
                scene_insert(&body);
                snapshot();
                ok &= require(copies(button)==1, "HUD continuity before arrival");
                for (const auto& kv : view)
                    if (std::memcmp(kv.second.fullId,button.fullId,16)==0)
                        ok &= require(scene_part_shelter_is_synthetic(kv.first)!=0,
                                      "waiting HUD touch ID is synthetic");
                const auto retained = restore(button, root);
                ok &= require(retained != 0 && scene_part_shelter_is_synthetic(retained),
                              "cache restore reuses waiting native shelter");
                snapshot();
                ok &= require(copies(button)==1, "cache restore cannot duplicate shelter");
                if (tp==1) { // root first: carried descendants reparent atomically
                    scene_insert(&root); snapshot();
                    for (const auto& kv : view)
                        if (std::memcmp(kv.second.fullId,button.fullId,16)==0)
                            ok &= require(kv.second.parentId==root.localId,
                                          "retained HUD child follows live root");
                    scene_insert(&button); scene_insert(&nested);
                } else { // child first: classify through retained ancestry
                    scene_insert(&nested); scene_insert(&button); scene_insert(&root);
                }
            }
            scene_insert(&world); snapshot();
            ok &= require(copies(root)==1 && copies(button)==1 && copies(nested)==1,
                          "one authoritative HUD row per UUID");
            ok &= require(scene_part_shelter_is_synthetic(button.localId)==0,
                          "live HUD touch ID remains authoritative");
            ok &= require(scene_part_shelter_lid_for_replacement(world.localId)!=0,
                          "world material-ready handoff is preserved");
            scene_part_shelter_admit(world.localId); snapshot();
            ok &= require(copies(world)==1 && !scene_part_shelter_handoff_open(),
                          "world admission completes shelter");
            // TeleportHandler restores the Haskell cache AFTER the loading
            // gate, often after all these real packets. That used to evict them.
            const auto restoredRoot = restore(root,body);
            const auto restoredButton = restore(button,root);
            const auto restoredNested = restore(nested,button);
            ok &= require(restoredRoot==root.localId &&
                          restoredButton==button.localId &&
                          restoredNested==nested.localId,
                          "late cache restore preserves destination wire IDs");
            snapshot();
            ok &= require(copies(button)==1 && view.count(button.localId)==1 &&
                          scene_find_by_uuid(button.fullId)==button.localId,
                          "HUD remains live and touchable after loading/cache restore");
        }
        for (unsigned flip=0; flip<4; ++flip) {
            auto te=button.faceData[0];
            te.colorR=static_cast<float>(flip%2); te.colorG=1-te.colorR;
            te.offsetS=flip%2 ? .5f : 0.f;
            // Same LocalID -> UUID lookup as SceneFFI.sceneUpdateTEByLid.
            CSceneObject wireTarget{};
            const bool found = scene_get_object(button.localId, &wireTarget) != 0;
            ok &= require(found, "terse HUD update finds destination LocalID");
            if (found) {
                scene_update_face_data(wireTarget.fullId,&te,1);
                scene_update_texture_ids(wireTarget.fullId,button.textureIDs[0],1);
            }
            snapshot();
            ok &= require(copies(button)==1, "no stale HUD overlay after color update");
            const auto live=view.find(button.localId);
            ok &= require(live!=view.end() && live->second.faceData[0].colorR==te.colorR
                          && live->second.faceData[0].offsetS==te.offsetS,
                          "HUD color and UV state reach the scene snapshot");
        }
    }
    // No native shelter (e.g. another cached avatar): cache first, then live
    // root, then cached child, then live child. Verify parent reassignment and
    // updates to the real LocalID without requiring a second full update.
    scene_clear();
    scene_insert(&body);
    const auto cachedRoot = restore(root, body);
    ok &= require(cachedRoot != 0 && cachedRoot != root.localId, "absent root continuity restored");
    scene_insert(&root);
    const auto cachedButton = restore(button, root);
    CSceneObject row{};
    ok &= require(scene_get_object(cachedButton, &row) && row.parentId==root.localId,
                  "cached child uses live parent UUID");
    scene_insert(&button);
    ok &= require(!scene_get_object(cachedRoot, &row) && !scene_get_object(cachedButton, &row) &&
                  scene_find_by_uuid(button.fullId)==button.localId,
                  "authoritative arrivals retire cache-first copies");
    std::printf("[HUD-TP-FIXTURE] rounds=4 flips=16 root-first/child-first/avatar-last world-control PASS=%u\n",
                ok ? 1u : 0u);
    return ok ? 0 : 1;
}

static int cacheCollisionFixture() {
    bool ok = true;
    // The Haskell and native shelter allocators both start at 0xFFE00000.
    // An older Haskell snapshot can contain a forearm absent from the current
    // native closure; its proposed ID must not drop it or overwrite a sibling.
    for (bool nativeShelter : {false, true}) {
        scene_clear();
        auto body = object(2000, 81, 47, 0, false);
        auto sibling = object(2001, 82, 9, body.localId, true);
        auto forearm = object(2002, 83, 9, body.localId, true);
        auto child = object(2003, 84, 9, forearm.localId, true);
        child.state = 0;
        scene_insert(&body);
        scene_insert(&sibling);
        uint32_t occupied = 0xFFE00000u;
        if (nativeShelter) {
            ok &= require(scene_part_shelter_refresh(body.fullId, body.localId)==1,
                          "collision source closure");
            scene_part_shelter_arm(body.fullId);
            scene_clear();
            body.localId += 100;
            sibling.localId += 100;
            sibling.parentId = body.localId;
            scene_insert(&body);
            occupied = scene_find_by_uuid(sibling.fullId);
            ok &= require(occupied && scene_part_shelter_is_synthetic(occupied),
                          "native sibling occupies proposed cache ID");
        } else {
            scene_remove(sibling.localId);
            sibling.localId = occupied;
            scene_insert(&sibling); // simulator LocalIDs are unrestricted u32
        }
        auto cached = forearm;
        cached.localId = occupied;
        const auto restored = scene_restore_cached_attachment(&cached, body.fullId);
        CSceneObject row{};
        ok &= require(restored && restored != occupied &&
                      scene_get_object(restored, &row) && row.parentId==body.localId,
                      "colliding forearm restored with a fresh ID");
        ok &= require(scene_get_object(occupied, &row) &&
                      std::memcmp(row.fullId, sibling.fullId, 16)==0,
                      "occupied sibling survives cache restore");
        cached = child;
        cached.localId = occupied; // force another collision for the descendant
        const auto restoredChild = scene_restore_cached_attachment(&cached, forearm.fullId);
        ok &= require(restoredChild && restoredChild != occupied &&
                      scene_get_object(restoredChild, &row) && row.parentId==restored,
                      "cached child follows newly allocated parent by UUID");
        forearm.localId += 100;
        forearm.parentId = body.localId;
        scene_insert(&forearm);
        scene_part_shelter_admit(forearm.localId);
        ok &= require(scene_get_object(restoredChild, &row) && row.parentId==forearm.localId,
                      "child follows authoritative forearm arrival");
        cached = forearm;
        cached.localId = occupied;
        ok &= require(scene_restore_cached_attachment(&cached, body.fullId)==0 &&
                      scene_find_by_uuid(forearm.fullId)==forearm.localId,
                      "late restore still preserves authoritative forearm");
        if (nativeShelter) {
            scene_insert(&sibling);
            ok &= require(scene_part_shelter_lid_for_replacement(sibling.localId)==occupied,
                          "world shelter retained until material-ready admission");
            scene_part_shelter_admit(sibling.localId);
            ok &= require(!scene_get_object(occupied, &row), "ready sibling retires shelter");
        }
    }
    std::printf("[CACHE-COLLISION-FIXTURE] simulator/native parent/child PASS=%u\n", ok ? 1u : 0u);
    return ok ? 0 : 1;
}

static int cacheLifecycleFixture() {
    bool ok = true;
    CSceneObject row{};
    // Cache-only forearms must have exactly the same readiness handoff as
    // native shelter parts, including a child whose packet never arrives.
    scene_clear();
    auto body = object(4000, 91, 47, 0, false);
    auto arm = object(4001, 92, 9, body.localId, true);
    auto child = object(4002, 93, 9, arm.localId, true);
    child.state = 0;
    scene_insert(&body);
    auto cached = arm; cached.localId = 0xFFE00000u;
    const uint32_t synArm = scene_restore_cached_attachment(&cached, body.fullId);
    cached = child; cached.localId = 0xFFE00000u;
    const uint32_t synChild = scene_restore_cached_attachment(&cached, arm.fullId);
    ok &= require(synArm && synChild, "cache-only forearm closure restored");
    scene_insert(&arm); // packet arrival is NOT graph/material readiness
    ok &= require(scene_get_object(synArm, &row) &&
                  scene_part_shelter_lid_for_replacement(arm.localId)==synArm,
                  "cache forearm survives arrival until graph admission");
    ok &= require(scene_get_object(synChild, &row) && row.parentId==synArm,
                  "undelivered child stays on continuity parent until handoff");
    scene_part_shelter_admit(arm.localId);
    ok &= require(!scene_get_object(synArm, &row) &&
                  scene_get_object(synChild, &row) && row.parentId==arm.localId,
                  "ready handoff preserves undelivered child");

    // A simulator owns all u32 IDs, including a just-allocated copy's ID.
    auto unrelated = object(synChild, 94, 9, 0, false);
    scene_insert(&unrelated);
    const uint32_t movedChild = scene_find_by_uuid(child.fullId);
    ok &= require(movedChild && movedChild!=synChild &&
                  scene_get_object(movedChild, &row) && row.parentId==arm.localId,
                  "later wire ID collision relocates continuity instead of overwriting it");
    scene_insert(&child);
    scene_part_shelter_admit(child.localId);
    ok &= require(scene_get_object(synChild, &row) &&
                  std::memcmp(row.fullId, unrelated.fullId, 16)==0,
                  "retirement cannot erase unrelated arrival at former synthetic ID");
    ok &= require(!scene_get_object(movedChild, &row), "relocated copy retires by UUID");

    // Children before parents: a HUD's ready packet is still unreachable
    // until its authoritative ancestry exists. Keep continuity in that gap.
    scene_clear();
    arm.state = 0xF1;
    scene_insert(&body); scene_insert(&arm); scene_insert(&child);
    scene_part_shelter_refresh(body.fullId, body.localId);
    scene_part_shelter_arm(body.fullId); scene_clear();
    body.localId+=100; arm.localId+=100; child.localId+=100;
    arm.parentId=body.localId; child.parentId=arm.localId;
    scene_insert(&body);
    const uint32_t hudChild = scene_find_by_uuid(child.fullId);
    scene_insert(&child);
    ok &= require(scene_get_object(hudChild, &row), "HUD child retains copy while wire parent absent");
    scene_insert(&arm);
    ok &= require(!scene_get_object(hudChild, &row) &&
                  scene_find_by_uuid(child.fullId)==child.localId,
                  "parent arrival reconciles waiting HUD child without another child update");
    // A loading timeout may run cache restore before the avatar is delivered.
    // Neither another timer nor another restore call may be needed to heal it.
    scene_clear();
    arm.state = 1;
    cached = child; cached.localId=0xFFE00000u;
    scene_restore_cached_attachment(&cached, arm.fullId);
    cached = arm; cached.localId=0xFFE00000u;
    scene_restore_cached_attachment(&cached, body.fullId);
    ok &= require(!scene_find_by_uuid(child.fullId), "late-body cache waits by UUID");
    scene_insert(&body);
    const uint32_t lateArm = scene_find_by_uuid(arm.fullId);
    const uint32_t lateChild = scene_find_by_uuid(child.fullId);
    ok &= require(lateArm && lateChild && scene_get_object(lateChild, &row) &&
                  row.parentId==lateArm, "body arrival publishes pending root and child");
    const uint64_t epoch = scene_cached_attachment_epoch();
    // Same UUID AND same numeric ID does not authorize cached expiry of a
    // now-live object. The copy moves; expiry removes only its provenance.
    arm.localId=lateArm; arm.parentId=body.localId;
    scene_insert(&arm);
    scene_expire_cached_attachment(arm.fullId, epoch);
    ok &= require(scene_get_object(lateArm, &row) && !scene_part_shelter_is_synthetic(lateArm),
                  "same UUID/ID real arrival survives deferred expiry");
    ok &= require(!scene_find_by_uuid(child.fullId), "explicit expiry removes retained descendants");
    scene_clear(); scene_insert(&body);
    cached=arm; cached.localId=0xFFE00000u;
    const uint32_t newSessionArm=scene_restore_cached_attachment(&cached,body.fullId);
    scene_expire_cached_attachment(arm.fullId, epoch);
    ok &= require(newSessionArm && scene_get_object(newSessionArm,&row),
                  "previous scene epoch cannot expire new login copies");
    scene_clear(); scene_insert(&body); scene_insert(&arm);
    cached=arm; cached.localId=0xFFE00000u;
    const uint32_t lateFallback=scene_restore_cached_attachment(&cached,body.fullId);
    ok &= require(lateFallback && lateFallback!=arm.localId &&
                  scene_find_by_uuid(arm.fullId)==arm.localId,
                  "live-before-cache world row keeps wire ID and readiness fallback");
    scene_part_shelter_admit(arm.localId);
    ok &= require(!scene_get_object(lateFallback,&row) &&
                  scene_restore_cached_attachment(&cached,body.fullId)==0,
                  "already-admitted world row does not regain stale fallback");
    // A kill probe at an unowned wire ID cannot kill a continuity copy.
    cached=child; cached.localId=0xFFE00000u;
    const uint32_t killCopy=scene_restore_cached_attachment(&cached,arm.fullId);
    scene_remove_batch(&killCopy,1);
    ok &= require(scene_get_object(killCopy,&row), "wire kill cannot identify a synthetic UUID");
    scene_insert(&child);
    scene_remove_batch(&child.localId,1);
    ok &= require(!scene_get_object(killCopy,&row) && !scene_find_by_uuid(child.fullId),
                  "authoritative kill removes both wire row and continuity copy");
    std::printf("[CACHE-LIFECYCLE-FIXTURE] readiness/late-ID-reuse/HUD-ancestry PASS=%u\n", ok ? 1u : 0u);
    return ok ? 0 : 1;
}

int main(int argc, char** argv) {
    if (argc == 2 && std::strcmp(argv[1], "--cache-lifecycle") == 0)
        return cacheLifecycleFixture();
    if (argc == 2 && std::strcmp(argv[1], "--cache-collision") == 0)
        return cacheCollisionFixture();
    if (argc == 2 && std::strcmp(argv[1], "--hud") == 0)
        return hudFixture();
    if (argc == 2 && std::strcmp(argv[1], "--classic") == 0)
        return classicFixture();
    bool ok = true;
    const bool featureOn = envEnabled("OPENGIRL_SYSTEM_BAKE_SUPPRESS");
    const uint8_t owner[16] = { 1, 0, 0, 0, 0, 0, 0, 0,
                                0, 0, 0, 0, 0, 0, 0, 0xA4 };

    CSceneObject body = object(100, 1, 47, 0, false);
    CSceneObject root = object(101, 10, 9, 100, false);
    CSceneObject arm  = object(102, 11, 9, 101, true);
    CSceneObject boot = object(103, 12, 9, 100, true);
    CSceneObject head = object(104, 13, 9, 101, true);
    ok &= require(scene_part_shelter_handoff_open() == 0,
                  "handoff gate begins closed");
    scene_insert(&body); scene_insert(&root); scene_insert(&arm);
    scene_insert(&boot); scene_insert(&head);
    /* Production records this only after the unchanged classifier has named
     * the current attachment a mesh head. */
    if (featureOn) scene_part_shelter_note_mesh_head(100, 104);

    ok &= require(scene_part_shelter_refresh(owner, 100) == 4,
                  "source closure expected all four parts");
    ok &= require(scene_part_shelter_arm(owner) == 4, "arm expected four");
    scene_clear();
    body = object(200, 1, 47, 0, false);
    scene_insert(&body);
    ok &= require(scene_part_shelter_handoff_open() != 0,
                  "destination body opens handoff gate");

    CPartAdmissionCensus c = census();
    const bool enabled = c.enabled != 0;
    const bool shelterHeadAtFirst =
        scene_part_shelter_has_mesh_head(200) != 0;
    ok &= require(c.expectedParts == 4, "arrival expected count");
    ok &= require(c.beardState == ((featureOn && enabled) ? 1u : 0u),
                  "arrival census begins at the shelter head-detail gate");
    if (enabled) {
        ok &= require(c.shelteredParts == 4 && c.coveredParts == 4,
                      "fixed zero-partial initial coverage");
    } else {
        ok &= require(c.shelteredParts == 0 && c.coveredParts == 0,
                      "NEGCTL exposes initial partial state");
    }

    insertReadyPart(201, 10, 200, false);
    insertReadyPart(202, 11, 201);
    const bool shelterHeadAtSecond =
        scene_part_shelter_has_mesh_head(200) != 0;
    c = census();
    ok &= require(c.admittedParts == 2, "first ready replacements admitted");
    ok &= require(scene_part_shelter_handoff_open() != 0,
                  "partial arrival keeps handoff gate open");
    ok &= require(enabled ? c.coveredParts == 4 : c.coveredParts == 2,
                  "coverage after first rotating batch");
    insertReadyPart(203, 12, 200);
    insertReadyPart(204, 13, 201);
    if (featureOn) scene_part_shelter_note_mesh_head(200, 204);
    const bool shelterHeadAfterArrival =
        scene_part_shelter_has_mesh_head(200) != 0;
    c = census();
    ok &= require(c.admittedParts == 4 && c.shelteredParts == 0,
                  "restore-on-complete retires shelter");
    ok &= require(scene_part_shelter_handoff_open() == 0,
                  "complete arrival closes handoff gate");

    /* Circuit-class ordering witness. The system detail is drawable before
     * the new head appears in frames 1/2; the same current-outfit key succeeds
     * in frame 3. Therefore the old rule's two drawn frames are an ordering
     * gap, not a pairing-key miss. The fixed rule consumes the already-armed
     * shelter provenance and draws zero across the whole arrival. */
    const uint32_t oldRuleDrawn =
        systemDrawn(/*featureOn=*/true, false, false)
      + systemDrawn(/*featureOn=*/true, false, false)
      + systemDrawn(/*featureOn=*/true, true, false);
    uint32_t beardDrawn = 0;
    beardDrawn += systemDrawn(featureOn, false, shelterHeadAtFirst);
    beardDrawn += systemDrawn(featureOn, false, shelterHeadAtSecond);
    beardDrawn += systemDrawn(featureOn, true, shelterHeadAfterArrival);
    const uint32_t expectedDrawn = !featureOn ? 3u : (enabled ? 0u : 2u);
    ok &= require(shelterHeadAtFirst == (featureOn && enabled),
                  "source mesh-head provenance follows shelter arm");
    ok &= require(shelterHeadAtSecond == (featureOn && enabled),
                  "old mesh head remains active before replacement");
    ok &= require(!shelterHeadAfterArrival,
                  "old mesh-head provenance retires with replacement");
    ok &= require(beardDrawn == expectedDrawn,
                  "beard draw count matches fixed/control policy");
    ok &= require(!headDetailShouldSuppress(true, true,
                                           /*m28Donor=*/true, true, true),
                  "M28 donor remains sovereign");
    std::printf("[M44D-FIXTURE] mode=%s old-rule-drawn=%u beard-drawn=%u "
                "current-head-at-first=0 shelter-head-at-first=%u "
                "key-after-head=1 verdict=ordering PASS=%u\n",
                !featureOn ? "NEGCTL" : (enabled ? "fixed" : "PART-NEGCTL"),
                oldRuleDrawn, beardDrawn, shelterHeadAtFirst ? 1u : 0u,
                ok ? 1u : 0u);

    /* A second TP deliberately never completes. */
    ok &= require(scene_part_shelter_refresh(owner, 200) == 4,
                  "completed destination refresh");
    ok &= require(scene_part_shelter_arm(owner) == 4, "second arm");
    scene_clear();
    body = object(300, 1, 47, 0, false);
    scene_insert(&body);
    ok &= require(scene_part_shelter_handoff_open() != 0,
                  "second destination reopens handoff gate");
    insertReadyPart(301, 10, 300, false);
    insertReadyPart(302, 11, 301);
    c = census();
    ok &= require(c.expectedParts == 4 && c.admittedParts == 2,
                  "never-complete cohort classified");
    ok &= require(scene_part_shelter_handoff_open() != 0,
                  "never-complete cohort remains fail-open");
    if (enabled) {
        ok &= require(c.shelteredParts == 2 && c.coveredParts == 4,
                      "never-complete remains fail-open covered");
    } else {
        ok &= require(c.shelteredParts == 0 && c.coveredParts == 2,
                      "NEGCTL never-complete stays partial");
    }

    CSceneObject rows[32]{};
    uint32_t rootLid = 0, direct = 0, required = 0, flags = 0;
    uint64_t generation = 0;
    scene_get_avatar_closure(owner, 999999, 1, rows, 32,
        &rootLid, &direct, &required, &flags, &generation);
    ok &= require(rootLid == 300 && required >= 2 && flags == 0,
                  "fresh UUID fallback closure ignores stale expected LID");

    std::printf("[M44A-FIXTURE] mode=%s incomplete-covered=%u "
                "never-admitted=%u never-sheltered=%u closure=%u PASS=%u\n",
                enabled ? "fixed" : "NEGCTL", c.coveredParts,
                c.admittedParts, c.shelteredParts, required, ok ? 1u : 0u);
    return ok ? 0 : 1;
}
