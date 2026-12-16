/* PIN_RENDER: handle-attached policy, no scene lock, no worker calls.
 * Included in mesh_cache.cpp to share its UUID inventory and leaf mutex. */
static uint64_t lod_successful_swaps=0;
static_assert(sizeof(MeshLodState) == 56, "Haskell diagnostic row ABI");
void mesh_lod_seed_impl(MeshBuffersHandle_C h, int32_t count) {
    /* [R3 2026-09-23] NO RECONCILER SEED FOR A LADDER MESH (residency design s3): creator LODs are retired for it, so
     * it is left UNSEEDED (lod_level -1), which the reconciler's filter skips outright (evict_stage_fold.h: level<0).
     * The bands-own-distance lock stays as the belt. A main-slot swap clears ladder_hash (mesh_cache.cpp). */
    if (h) { h->lod_level = (h->ladder_hash != 0) ? -1 : 0; h->lod_high_count = count; }
}
uint32_t mesh_lod_snapshot_impl(MeshLodState* out, uint32_t cap) {
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    uint32_t n = 0;
    for (const auto& kv : g_mesh_by_uuid) {
        auto* h = kv.second;
        if (out && n < cap) {
            auto& r = out[n]; r = {};
            memcpy(r.uuid, h->uuid, 16);
            r.level = h->lod_level; r.high_count = h->lod_high_count;
            r.band_memo = h->lod_band_memo;
            /* [DEDUP C2 arm (a)] a band-carrying handle reads LOCKED when bands own distance. */
            r.locked = (h->lod_locked || dedup_handle_locked_by_bands(h)) ? 1 : 0;
            r.inflight = h->lod_inflight; r.swap_frame = h->lod_swap_frame;
            r.reserved[0] = h->lod_swap_valid;
            r.epoch = h->promote_epoch.load(std::memory_order_relaxed);
            r.tier = h->tier_state.load(std::memory_order_relaxed);
        }
        ++n;
    }
    return n;
}
void mesh_lod_memo_impl(const uint8_t* uuid, int32_t band) {
    if (auto* h = mesh_lookup_by_uuid_impl(uuid)) h->lod_band_memo = band;
}
void mesh_lod_inflight_impl(const uint8_t* uuid) {
    if (auto* h = mesh_lookup_by_uuid_impl(uuid)) h->lod_inflight = 1;
}
void mesh_lod_outcome_impl(const uint8_t* uuid, uint64_t frame, int32_t rc) {
    if(rc==0) ++lod_successful_swaps;
    if (auto* h = mesh_lookup_by_uuid_impl(uuid)) {
        h->lod_inflight = 0;
        h->lod_swap_frame = frame;
        h->lod_swap_valid = 1;
        if (rc == 2) h->lod_locked = 1;
    }
}
void mesh_lod_clear_all_impl(void) {
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    for (const auto& kv : g_mesh_by_uuid) {
        auto* h = kv.second;
        h->lod_level = -1; h->lod_high_count = 0; h->lod_band_memo = -1;
        h->lod_locked = 0; h->lod_inflight = 0;
        // Dead clearMeshCache did not reset swap frames. No live TP hook.
    }
}

// PIN_RENDER: scalar telemetry, no state marshal on the normal frame path.
void mesh_lod_telemetry_impl(uint64_t* out) {
    if(!out) return;
    std::fill(out,out+7,0);
    std::lock_guard<std::mutex> lock(g_live_mesh_mutex);
    for(const auto& kv:g_mesh_by_uuid) {
        const auto* h=kv.second;
        if(h->lod_level>=0) { ++out[0]; ++out[1+std::min(h->lod_level,3)]; }
        if(h->lod_locked) ++out[5];
    }
    out[6]=lod_successful_swaps;
}