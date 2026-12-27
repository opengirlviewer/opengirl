/*
 * audio_bridge.c — Thin C wrapper around miniaudio for Haskell FFI.
 *
 * miniaudio structs (ma_engine, ma_sound) are large and opaque from
 * Haskell's perspective. This bridge handles allocation and provides
 * simple function signatures that map cleanly to foreign import ccall.
 *
 * Thread safety: an atomic `shutting_down` flag prevents callbacks from
 * accessing the engine during teleport shutdown. All public functions
 * check this flag + NULL pointers before touching miniaudio.
 */

#include <stdlib.h>
#include <stdio.h>
#include <string.h>   /* memset — explicit decl avoids implicit-fn cold-clang-build fatal (fix-integration-3) */
#include "miniaudio.h"

/* ── Atomic shutdown flag ─────────────────────────────────────────── */

/*
 * 0 = engine live, safe to call
 * 1 = engine shutting down / shut down, all calls become no-ops
 *
 * On MSVC we use InterlockedExchange / InterlockedCompareExchange,
 * on GCC/MinGW we use __atomic builtins.
 */
static volatile long g_audio_shutdown = 1;  /* starts shut down (no engine yet) */

#ifdef _MSC_VER
#include <intrin.h>
static inline int  audio_is_shutdown(void) { return _InterlockedCompareExchange(&g_audio_shutdown, 0, 0) != 0; }
static inline void audio_set_shutdown(int v) { _InterlockedExchange(&g_audio_shutdown, v); }
#else
static inline int  audio_is_shutdown(void) { return __atomic_load_n(&g_audio_shutdown, __ATOMIC_ACQUIRE); }
static inline void audio_set_shutdown(int v) { __atomic_store_n(&g_audio_shutdown, v, __ATOMIC_RELEASE); }
#endif

/* ── Engine lifecycle ─────────────────────────────────────────────── */

ma_engine* ma_engine_alloc(void) {
    return (ma_engine*)calloc(1, sizeof(ma_engine));
}

/* Returns 0 (MA_SUCCESS) on success, negative on error. */
int ma_engine_init_default(ma_engine* pEngine) {
    if (!pEngine) return -1;
    /* Force engine to 44100 Hz to match MP3 streams — eliminates resampling.
     * Without this, the engine runs at device native rate (typically 48000 Hz)
     * and resamples every stream, which was causing distortion. */
    ma_engine_config cfg = ma_engine_config_init();
    cfg.sampleRate = 44100;
    int r = (int)ma_engine_init(&cfg, pEngine);
    if (r == 0) {
        audio_set_shutdown(0);  /* engine is live */
        ma_device* dev = ma_engine_get_device(pEngine);
        if (dev) {
            fprintf(stderr, "[AUDIO] Engine init: device=%uHz %uch | engine=%uHz (forced 44100)\n",
                    dev->playback.internalSampleRate,
                    dev->playback.internalChannels,
                    ma_engine_get_sample_rate(pEngine));
        } else {
            fprintf(stderr, "[AUDIO] Engine initialized at 44100Hz\n");
        }
        fflush(stderr);
    }
    return r;
}

/*
 * ma_engine_shutdown_safe: cooperative shutdown.
 * Sets the atomic flag FIRST so callbacks become no-ops,
 * then uninits the engine. Does NOT free the pointer
 * (caller may reinit).
 */
void ma_engine_shutdown_safe(ma_engine* pEngine) {
    if (!pEngine) return;
    audio_set_shutdown(1);  /* signal all callbacks to stop */
    fprintf(stderr, "[AUDIO] Engine shutdown (safe)\n");
    fflush(stderr);
    ma_engine_uninit(pEngine);
}

/*
 * ma_engine_reinit: reinitialize a previously shut-down engine.
 * The ma_engine struct must still be allocated (not freed).
 * Returns 0 on success.
 */
int ma_engine_reinit(ma_engine* pEngine) {
    if (!pEngine) return -1;
    /* Ensure shutdown flag is set before reinit */
    audio_set_shutdown(1);
    /* Zero the struct to clear stale state from the old engine */
    memset(pEngine, 0, sizeof(ma_engine));
    int r = (int)ma_engine_init(NULL, pEngine);
    if (r == 0) {
        audio_set_shutdown(0);
        fprintf(stderr, "[AUDIO] Engine reinitialized\n");
        fflush(stderr);
    } else {
        fprintf(stderr, "[AUDIO] Engine reinit FAILED: %d\n", r);
        fflush(stderr);
    }
    return r;
}

void ma_engine_free(ma_engine* pEngine) {
    if (pEngine) {
        audio_set_shutdown(1);
        ma_engine_uninit(pEngine);
        free(pEngine);
    }
}

/* Query whether the engine is in shutdown state (for Haskell FFI). */
int ma_engine_is_shutdown(void) {
    return audio_is_shutdown();
}

/* ── Fire-and-forget playback ─────────────────────────────────────── */

int ma_engine_play_sound_simple(ma_engine* pEngine, const char* pFilePath) {
    if (!pEngine || !pFilePath || audio_is_shutdown()) return -1;
    return (int)ma_engine_play_sound(pEngine, pFilePath, NULL);
}

/* ── Sound object lifecycle ───────────────────────────────────────── */

ma_sound* ma_sound_alloc(void) {
    return (ma_sound*)calloc(1, sizeof(ma_sound));
}

int ma_sound_init_file(ma_engine* pEngine, const char* pFilePath,
                       ma_uint32 flags, ma_sound* pSound) {
    if (!pEngine || !pFilePath || !pSound || audio_is_shutdown()) return -1;
    return (int)ma_sound_init_from_file(pEngine, pFilePath, flags, NULL, NULL, pSound);
}

void ma_sound_free(ma_sound* pSound) {
    if (pSound) {
        ma_sound_uninit(pSound);
        free(pSound);
    }
}

/* ── Listener ─────────────────────────────────────────────────────── */

void ma_engine_listener_set_pos(ma_engine* pEngine, float x, float y, float z) {
    if (!pEngine || audio_is_shutdown()) return;
    ma_engine_listener_set_position(pEngine, 0, x, y, z);
}

void ma_engine_listener_set_dir(ma_engine* pEngine, float x, float y, float z) {
    if (!pEngine || audio_is_shutdown()) return;
    ma_engine_listener_set_direction(pEngine, 0, x, y, z);
}

void ma_engine_listener_set_up(ma_engine* pEngine, float x, float y, float z) {
    if (!pEngine || audio_is_shutdown()) return;
    ma_engine_listener_set_world_up(pEngine, 0, x, y, z);
}

/* ── Sound 3D position ────────────────────────────────────────────── */

void ma_sound_set_pos(ma_sound* pSound, float x, float y, float z) {
    if (!pSound || audio_is_shutdown()) return;
    ma_sound_set_position(pSound, x, y, z);
}

void ma_sound_set_vol(ma_sound* pSound, float volume) {
    if (!pSound || audio_is_shutdown()) return;
    ma_sound_set_volume(pSound, volume);
}

void ma_sound_set_looping_bridge(ma_sound* pSound, int looping) {
    if (!pSound || audio_is_shutdown()) return;
    ma_sound_set_looping(pSound, looping ? MA_TRUE : MA_FALSE);
}

/* Length in seconds, 0 when the decoder can't tell. */
float ma_sound_seconds_bridge(ma_sound* pSound) {
    float seconds = 0.0f;
    if (!pSound || audio_is_shutdown()) return 0.0f;
    if (ma_sound_get_length_in_seconds(pSound, &seconds) != MA_SUCCESS) return 0.0f;
    return seconds;
}

int ma_sound_start_bridge(ma_sound* pSound) {
    if (!pSound || audio_is_shutdown()) return -1;
    return (int)ma_sound_start(pSound);
}

int ma_sound_stop_bridge(ma_sound* pSound) {
    if (!pSound || audio_is_shutdown()) return -1;
    return (int)ma_sound_stop(pSound);
}

/* Master volume */
int ma_engine_set_vol(ma_engine* pEngine, float volume) {
    if (!pEngine || audio_is_shutdown()) return -1;
    return (int)ma_engine_set_volume(pEngine, volume);
}
