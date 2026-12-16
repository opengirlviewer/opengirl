/*
 * audio_stream.c — Streaming audio data source for Shoutcast/Icecast MP3 streams.
 *
 * Architecture:
 *   Haskell HTTP thread -> pushes raw MP3 bytes -> libmpg123 decodes -> PCM ring buffer
 *   miniaudio audio thread -> custom data source reads PCM from ring buffer
 *
 * Uses libmpg123's streaming feed API (mpg123_open_feed / mpg123_feed /
 * mpg123_read) which maintains the MP3 bit reservoir correctly across
 * arbitrary input boundaries -- no frame-level decode failures.
 *
 * Deferred init: the ring buffer is NOT created until mpg123 reports the
 * stream format (MPG123_NEW_FORMAT). The sound must be initialized AFTER
 * stream_source_is_ready() returns 1.
 *
 * Thread safety: all public functions check for NULL + active flag.
 * The audio_is_shutdown() check (from audio_bridge.c) prevents the
 * data source read callback from touching a dead engine during TP.
 */

#include "mpg123.h"
#include "miniaudio.h"
#include <string.h>
#include <stdlib.h>
#include <stdio.h>
#include <math.h>

/* Use pthreads on MinGW/Linux, Windows native on MSVC */
#ifdef _MSC_VER
#include <windows.h>
typedef CRITICAL_SECTION stream_mutex_t;
#define stream_mutex_init(m)    InitializeCriticalSection(m)
#define stream_mutex_destroy(m) DeleteCriticalSection(m)
#define stream_mutex_lock(m)    EnterCriticalSection(m)
#define stream_mutex_unlock(m)  LeaveCriticalSection(m)
#else
#include <pthread.h>
typedef pthread_mutex_t stream_mutex_t;
#define stream_mutex_init(m)    pthread_mutex_init(m, NULL)
#define stream_mutex_destroy(m) pthread_mutex_destroy(m)
#define stream_mutex_lock(m)    pthread_mutex_lock(m)
#define stream_mutex_unlock(m)  pthread_mutex_unlock(m)
#endif

/* Import the shutdown check from audio_bridge.c */
extern int ma_engine_is_shutdown(void);

/* ── Platform-portable monotonic clock ───────────────────────────────── */

#ifdef _WIN32
#include <windows.h>
static double get_monotonic_seconds(void) {
    static LARGE_INTEGER freq = {0};
    LARGE_INTEGER now;
    if (freq.QuadPart == 0) QueryPerformanceFrequency(&freq);
    QueryPerformanceCounter(&now);
    return (double)now.QuadPart / (double)freq.QuadPart;
}
#else
#include <time.h>
static double get_monotonic_seconds(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (double)ts.tv_sec + (double)ts.tv_nsec / 1e9;
}
#endif

/* ── On Air visualizer: cheap FFT spectrum analyzer ──────────────────────
 * RATE DECOUPLING (2026-06-21): the FFT recompute is now DRIVEN BY THE WORKER'S
 * 50 Hz timer (spectrumLoop -> recomputeStreamSpectrum), NOT by the audio
 * callback. The audio callback (spec_feed) only does the cheap part: it copies
 * the just-read PCM (mono-mixed) into a continuous sliding ring buffer. The
 * actual FFT runs from spec_recompute() on the LATEST SPEC_FFT_N samples in
 * that ring whenever the worker asks (every ~20 ms).
 *
 * Why: previously the FFT ran inside the audio callback once per full 512-sample
 * window. The recompute rate was therefore tied to how the device callback fed
 * PCM — with a large device period the bars stepped in chunky bursts (looked
 * ~2 Hz) even though samples flow at 44.1k/s. Driving the FFT from the worker's
 * fixed 50 Hz tick makes the visible update rate EXACTLY the emit rate (~50 Hz),
 * independent of the miniaudio buffer/period size. A torn read of the ring (the
 * audio thread writing while the worker thread reads) is visually harmless (it's
 * candy), so no lock. g_spectrum likewise read lock-free. (yeuph 2026-06-21) */
#define SPEC_FFT_N  512
#define SPEC_BANDS  24
static volatile int g_specEnabled = 0;
static float g_spectrum[SPEC_BANDS];     /* smoothed band levels 0..1 */
/* Sliding mono-PCM ring: the audio callback appends the newest samples here;
 * spec_recompute() pulls the latest SPEC_FFT_N out (oldest..newest) for the FFT. */
static float g_specRing[SPEC_FFT_N];     /* circular mono sample ring */
static volatile int g_specRingPos = 0;   /* next write index (mod SPEC_FFT_N) */
static volatile long long g_specRingFilled = 0; /* total mono samples ever written */
/* TEMP (strip): count FFT recomputes so the worker can log the real rate. */
static volatile long long g_specRecomputeCount = 0;

/* In-place iterative radix-2 FFT (n must be a power of two). */
static void spec_fft(float* re, float* im, int n) {
    int i, j = 0;
    for (i = 1; i < n; i++) {
        int bit = n >> 1;
        for (; j & bit; bit >>= 1) j ^= bit;
        j ^= bit;
        if (i < j) {
            float tr = re[i]; re[i] = re[j]; re[j] = tr;
            float ti = im[i]; im[i] = im[j]; im[j] = ti;
        }
    }
    for (int len = 2; len <= n; len <<= 1) {
        float ang = -6.28318530717959f / (float)len;
        float wr = cosf(ang), wi = sinf(ang);
        for (i = 0; i < n; i += len) {
            float cwr = 1.0f, cwi = 0.0f;
            for (int k = 0; k < len/2; k++) {
                int a = i + k, b = a + len/2;
                float xr = re[b]*cwr - im[b]*cwi;
                float xi = re[b]*cwi + im[b]*cwr;
                re[b] = re[a] - xr; im[b] = im[a] - xi;
                re[a] += xr;        im[a] += xi;
                float ncwr = cwr*wr - cwi*wi;
                cwi = cwr*wi + cwi*wr; cwr = ncwr;
            }
        }
    }
}

/* CHEAP append-only feed (runs in the audio callback). Mono-mix the just-read
 * PCM and write it into the continuous sliding ring. NO FFT here — the FFT is
 * driven by the worker's 50 Hz timer via spec_recompute(). O(frames). */
static void spec_feed(const float* pcm, int frames, int ch) {
    if (ch < 1) ch = 1;
    int pos = g_specRingPos;
    for (int f = 0; f < frames; f++) {
        float m = 0.0f;
        for (int c = 0; c < ch; c++) m += pcm[(size_t)f*ch + c];
        m /= (float)ch;
        if (m != m) m = 0.0f;                /* NaN guard */
        g_specRing[pos] = m;
        pos++; if (pos >= SPEC_FFT_N) pos = 0;
    }
    g_specRingPos = pos;
    g_specRingFilled += frames;
}

/* Compute the banded magnitude spectrum from the LATEST SPEC_FFT_N samples in
 * the sliding ring and update g_spectrum (instant attack / smoothed decay).
 * Called from the worker's 50 Hz spectrumLoop (FFI: recompute_stream_spectrum)
 * so the visible update rate is fixed at the tick rate, NOT the audio buffer
 * cadence. Cheap: one N=512 FFT (~negligible) per call. */
static void spec_recompute(void) {
    static float win[SPEC_FFT_N], re[SPEC_FFT_N], im[SPEC_FFT_N];
    g_specRecomputeCount++;
    /* Snapshot the ring oldest..newest. g_specRingPos is the NEXT write slot, so
     * the oldest sample currently in the ring sits at g_specRingPos. */
    int start = g_specRingPos;
    for (int i = 0; i < SPEC_FFT_N; i++) {
        int idx = start + i; if (idx >= SPEC_FFT_N) idx -= SPEC_FFT_N;
        win[i] = g_specRing[idx];
    }
    /* Remove DC: subtract the window mean. A DC offset (or near-DC leakage)
     * otherwise dumps constant energy into the lowest bins and pins the bass
     * bars to the top regardless of the music. (yeuph 2026-06-21) */
    float dc = 0.0f;
    for (int i = 0; i < SPEC_FFT_N; i++) dc += win[i];
    dc /= (float)SPEC_FFT_N;
    for (int i = 0; i < SPEC_FFT_N; i++) {
        float w = 0.5f - 0.5f*cosf(6.28318530717959f*(float)i/(float)(SPEC_FFT_N-1)); /* Hann */
        re[i] = (win[i] - dc)*w; im[i] = 0.0f;
    }
    spec_fft(re, im, SPEC_FFT_N);
    int half = SPEC_FFT_N/2;
    /* LINEAR bands over bins [loBin, maxBin]: the old log mapping collapsed the
     * lowest ~4 bands onto bin 1 (all reading the same sub-bass), so the bass bars
     * stuck to the top. Linear gives each bar its own distinct bin range so they
     * actually move; loBin=2 skips the DC-adjacent bins; maxBin caps the dead
     * highs. (yeuph 2026-06-21) */
    int loBin = 2;
    int maxBin = 140; if (maxBin > half) maxBin = half;
    int span = maxBin - loBin; if (span < SPEC_BANDS) span = SPEC_BANDS;
    for (int b = 0; b < SPEC_BANDS; b++) {
        int lo = loBin + (b * span) / SPEC_BANDS;
        int hi = loBin + ((b + 1) * span) / SPEC_BANDS;
        if (lo < 1) lo = 1; if (hi > half) hi = half; if (hi <= lo) hi = lo + 1;
        float sum = 0.0f;
        for (int k = lo; k < hi; k++)
            sum += sqrtf(re[k]*re[k] + im[k]*im[k]);
        float avg = sum / (float)(hi - lo);
        float lvl = avg * 0.13f;           /* gain (lower = more headroom/range) */
        lvl = lvl / (1.0f + lvl);           /* soft knee → 0..1 */
        /* Instant attack, smoothed decay. Decay runs at the worker's 50 Hz tick
         * now (was the ~86 Hz window rate); 0.40/tick → a bar falls ~halfway in
         * ~1.3 ticks (~26 ms) and to the floor in ~80 ms: responsive but smooth. */
        if (lvl > g_spectrum[b]) g_spectrum[b] = lvl;            /* instant attack */
        else g_spectrum[b] += (lvl - g_spectrum[b]) * 0.40f;     /* smoothed fall-off */
        if (g_spectrum[b] < 0.0f) g_spectrum[b] = 0.0f;
        if (g_spectrum[b] > 1.0f) g_spectrum[b] = 1.0f;
    }
}

/* FFI: recompute the spectrum from the latest PCM ring. Called by the worker's
 * 50 Hz spectrumLoop just before reading. No-op (cheap) while disabled. */
void recompute_stream_spectrum(void) {
    if (g_specEnabled) spec_recompute();
}

/* FFI: turn the analyzer on/off. Off → zero the bars so they don't freeze. */
void stream_set_spectrum_enabled(int on) {
    g_specEnabled = on ? 1 : 0;
    if (!on) {
        for (int i = 0; i < SPEC_BANDS; i++) g_spectrum[i] = 0.0f;
        g_specRingPos = 0;
        g_specRingFilled = 0;
        /* leave the ring contents; they get overwritten when re-enabled */
    }
}

/* FFI (TEMP — strip): snapshot the recompute counter so the worker can compute
 * the real FFT rate per second for the [VIZ-RATE] diagnostic. */
long long stream_spectrum_recompute_count(void) {
    return g_specRecomputeCount;
}

/* FFI: copy the current band levels (cheap — 16 floats). Returns count copied. */
int stream_get_spectrum(float* out, int n) {
    int count = n < SPEC_BANDS ? n : SPEC_BANDS;
    for (int i = 0; i < count; i++) out[i] = g_spectrum[i];
    return count;
}

/* PCM ring buffer: 10 seconds -- ~3.4 MB at 44.1kHz stereo float.
 * Larger buffer absorbs CPU spikes during TP scene loads. */
#define PCM_BUF_FRAMES (44100 * 10)
/* Pre-buffer: 2 seconds before starting playback */
#define PREBUF_FRAMES  (44100 * 2)
/* Decode output buffer: 16KB = ~4000 float samples = ~2000 stereo frames per read call */
#define DECODE_BUF_SIZE (16384)

/* ── Stream source struct ─────────────────────────────────────────────── */

typedef struct {
    ma_data_source_base base;
    /* PCM ring buffer (lock-free, single producer / single consumer) */
    ma_pcm_rb pcmRB;
    int       pcmRBReady;        /* 1 once ring buffer is initialized */
    /* libmpg123 decoder handle */
    mpg123_handle *mh;
    stream_mutex_t decodeMtx;    /* protects mpg123 feed + read */
    /* Stream format (detected from first decoded frame) */
    int sampleRate;
    int channels;
    int formatKnown;
    /* Buffering state */
    volatile int totalFramesDecoded; /* total frames pushed to ring buffer */
    volatile int prebufDone;         /* 1 once we have enough buffered data */
    volatile int active;             /* 0 = stopped, all callbacks become no-ops */
    /* Diagnostics */
    volatile long long framesConsumed;  /* total frames read by audio thread */
    volatile long long framesProduced;  /* total frames written to ring buffer */
    volatile long long bytesReceived;   /* total raw MP3 bytes received */
    volatile int       pushCount;       /* number of push_bytes calls */
    volatile int       underrunCount;   /* times audio thread got zero frames from ring buffer */
    volatile int       sampleProbeCount;/* log first N callbacks after prebuf */
    double             diagStartTime;   /* monotonic seconds when diag started */
    int                diagCount;       /* number of diagnostic prints */
} StreamSource;

/* ── Data source vtable callbacks ─────────────────────────────────────── */

static ma_result stream_ds_read(ma_data_source* pDS, void* pFramesOut,
                                ma_uint64 frameCount, ma_uint64* pFramesRead)
{
    StreamSource* s = (StreamSource*)pDS;
    ma_uint32 want = (ma_uint32)frameCount;
    float* out = (float*)pFramesOut;
    int ch = s->channels > 0 ? s->channels : 2;

    /* If stream is stopped, engine is shutting down, or ring buffer not ready -> silence */
    if (!s->active || ma_engine_is_shutdown() || !s->pcmRBReady || !s->prebufDone) {
        memset(out, 0, want * ch * sizeof(float));
        if (pFramesRead) *pFramesRead = want;
        return MA_SUCCESS;
    }

    /* Pull decoded PCM from ring buffer */
    ma_uint32 got = 0;
    while (got < want) {
        ma_uint32 avail = want - got;
        void* pBuf;
        ma_result r = ma_pcm_rb_acquire_read(&s->pcmRB, &avail, &pBuf);
        if (r != MA_SUCCESS || avail == 0) break;
        memcpy(out + (size_t)got * ch, pBuf, (size_t)avail * ch * sizeof(float));
        ma_pcm_rb_commit_read(&s->pcmRB, avail);
        got += avail;
    }
    /* Soft-clip: MP3 decoding can produce values slightly outside [-1,1].
     * Hard-clipping these prevents digital distortion in the audio output. */
    {
        int samples = (int)got * ch;
        for (int i = 0; i < samples; i++) {
            if (out[i] > 1.0f) out[i] = 1.0f;
            else if (out[i] < -1.0f) out[i] = -1.0f;
        }
    }

    /* On Air visualizer: feed the just-read PCM to the spectrum analyzer.
     * Gated — only runs while the viewer has the On Air panel open. */
    if (g_specEnabled && got > 0) spec_feed(out, (int)got, ch);

    /* Fill remainder with silence */
    if (got < want) {
        memset(out + (size_t)got * ch, 0,
               (size_t)(want - got) * ch * sizeof(float));
        if (got == 0 && s->prebufDone) s->underrunCount++;
    }

    /* PCM sample probe: log first 5 callbacks after prebuf to check decode quality */
    if (s->sampleProbeCount < 5 && got > 0) {
        s->sampleProbeCount++;
        float minV = out[0], maxV = out[0], absMax = 0;
        int nanCount = 0, infCount = 0;
        int samples = (int)got * ch;
        for (int i = 0; i < samples && i < 4096; i++) {
            float v = out[i];
            if (v != v) { nanCount++; continue; }  /* NaN check */
            if (v > 1e30f || v < -1e30f) { infCount++; continue; }
            if (v < minV) minV = v;
            if (v > maxV) maxV = v;
            float a = v < 0 ? -v : v;
            if (a > absMax) absMax = a;
        }
        fprintf(stderr, "[PCM-PROBE] cb#%d got=%u samples=%d min=%.4f max=%.4f absMax=%.4f nan=%d inf=%d\n",
                s->sampleProbeCount, got, samples, minV, maxV, absMax, nanCount, infCount);
        fflush(stderr);
    }

    /* Diagnostics: track consumption rate */
    s->framesConsumed += got;
    if (s->diagCount < 30) {
        double now = get_monotonic_seconds();
        double elapsed = now - s->diagStartTime;
        if (elapsed > 5.0 * (s->diagCount + 1)) {
            ma_uint32 rbAvail = ma_pcm_rb_available_read(&s->pcmRB);
            fprintf(stderr, "[MUSIC-DIAG] t=%.1fs consumed=%lld produced=%lld "
                    "avail=%u bytes=%lld pushes=%d underruns=%d\n",
                    elapsed, s->framesConsumed, s->framesProduced,
                    rbAvail, s->bytesReceived, s->pushCount,
                    s->underrunCount);
            fflush(stderr);
            s->diagCount++;
        }
    }

    if (pFramesRead) *pFramesRead = want;
    return MA_SUCCESS;
}

static ma_result stream_ds_seek(ma_data_source* pDS, ma_uint64 frameIndex)
{
    (void)pDS; (void)frameIndex;
    return MA_NOT_IMPLEMENTED;
}

static ma_result stream_ds_get_data_format(ma_data_source* pDS,
    ma_format* pFmt, ma_uint32* pCh, ma_uint32* pRate,
    ma_channel* pMap, size_t mapCap)
{
    StreamSource* s = (StreamSource*)pDS;
    if (pFmt)  *pFmt  = ma_format_f32;
    if (pCh)   *pCh   = (ma_uint32)(s->channels > 0 ? s->channels : 2);
    if (pRate) *pRate  = (ma_uint32)(s->sampleRate > 0 ? s->sampleRate : 44100);
    if (pMap && mapCap > 0) memset(pMap, 0, mapCap * sizeof(ma_channel));
    return MA_SUCCESS;
}

static ma_result stream_ds_get_cursor(ma_data_source* pDS, ma_uint64* pCursor)
{
    (void)pDS;
    if (pCursor) *pCursor = 0;
    return MA_NOT_IMPLEMENTED;
}

static ma_result stream_ds_get_length(ma_data_source* pDS, ma_uint64* pLen)
{
    (void)pDS;
    if (pLen) *pLen = 0;
    return MA_NOT_IMPLEMENTED;
}

static ma_data_source_vtable g_stream_vtable = {
    stream_ds_read,
    stream_ds_seek,
    stream_ds_get_data_format,
    stream_ds_get_cursor,
    stream_ds_get_length,
    NULL, /* onSetLooping */
    0     /* flags */
};

/* ── Internal: drain decoded PCM from mpg123 into ring buffer ────────── */

static void drain_decoded(StreamSource* s)
{
    if (!s->pcmRBReady || !s->active) return;

    float decodeBuf[DECODE_BUF_SIZE / sizeof(float)];
    int ch = s->channels;

    for (;;) {
        /* Only read as much as the ring buffer can accept -- mpg123 retains
         * any un-read decoded data internally, so nothing is lost. */
        ma_uint32 writeAvail = ma_pcm_rb_available_write(&s->pcmRB);
        if (writeAvail == 0) break;

        size_t maxBytes = (size_t)writeAvail * ch * sizeof(float);
        if (maxBytes > sizeof(decodeBuf)) maxBytes = sizeof(decodeBuf);

        size_t done = 0;
        int ret = mpg123_read(s->mh, decodeBuf, maxBytes, &done);

        if (done > 0) {
            int frames = (int)(done / (sizeof(float) * ch));

            /* Write to ring buffer */
            int off = 0, rem = frames;
            while (rem > 0) {
                ma_uint32 f = (ma_uint32)rem;
                void* pBuf;
                if (ma_pcm_rb_acquire_write(&s->pcmRB, &f, &pBuf) != MA_SUCCESS
                    || f == 0) break;
                memcpy(pBuf, decodeBuf + off * ch, (size_t)f * ch * sizeof(float));
                ma_pcm_rb_commit_write(&s->pcmRB, f);
                off += f; rem -= f;
            }
            int written = off;
            s->totalFramesDecoded += written;
            s->framesProduced += written;

            /* Mark pre-buffer complete once we have enough data */
            if (!s->prebufDone && s->totalFramesDecoded >= PREBUF_FRAMES) {
                s->prebufDone = 1;
                s->diagStartTime = get_monotonic_seconds();
                fprintf(stderr, "[MUSIC] Pre-buffer done (%d frames)\n",
                        s->totalFramesDecoded);
                fflush(stderr);
            }
        }

        if (ret == MPG123_NEED_MORE || ret == MPG123_ERR || ret == MPG123_DONE)
            break;
        /* MPG123_OK or MPG123_NEW_FORMAT: keep reading */
        if (ret == MPG123_NEW_FORMAT) {
            /* Format already handled in push_bytes, just continue */
        }
    }
}

/* ── Public API ───────────────────────────────────────────────────────── */

StreamSource* stream_source_create(void)
{
    StreamSource* s = (StreamSource*)calloc(1, sizeof(StreamSource));
    if (!s) return NULL;

    ma_data_source_config dsCfg = ma_data_source_config_init();
    dsCfg.vtable = &g_stream_vtable;
    if (ma_data_source_init(&dsCfg, &s->base) != MA_SUCCESS) {
        free(s);
        return NULL;
    }

    /* Create mpg123 decoder in feed mode */
    int err;
    s->mh = mpg123_new(NULL, &err);
    if (!s->mh) {
        fprintf(stderr, "[MUSIC] mpg123_new failed: %d\n", err);
        fflush(stderr);
        ma_data_source_uninit(&s->base);
        free(s);
        return NULL;
    }

    /* Force float output -- matches miniaudio's ma_format_f32 directly */
    mpg123_param(s->mh, MPG123_ADD_FLAGS, MPG123_FORCE_FLOAT, 0.0);
    /* Quiet mode -- don't print warnings to stderr */
    mpg123_param(s->mh, MPG123_ADD_FLAGS, MPG123_QUIET, 0.0);

    if (mpg123_open_feed(s->mh) != MPG123_OK) {
        fprintf(stderr, "[MUSIC] mpg123_open_feed failed\n");
        fflush(stderr);
        mpg123_delete(s->mh);
        ma_data_source_uninit(&s->base);
        free(s);
        return NULL;
    }

    /* Defaults -- will be updated when mpg123 detects format */
    s->sampleRate    = 44100;
    s->channels      = 2;
    s->formatKnown   = 0;
    s->pcmRBReady    = 0;
    s->totalFramesDecoded = 0;
    s->prebufDone    = 0;

    stream_mutex_init(&s->decodeMtx);
    s->active = 1;

    return s;
}

/* Returns 1 when at least one frame has been decoded and the format is known. */
int stream_source_is_ready(StreamSource* s)
{
    return (s && s->active && s->formatKnown && s->pcmRBReady) ? 1 : 0;
}

int stream_source_get_sample_rate(StreamSource* s)
{
    return s ? s->sampleRate : 0;
}

int stream_source_get_channels(StreamSource* s)
{
    return s ? s->channels : 0;
}

void stream_source_push_bytes(StreamSource* s, const unsigned char* data, int len)
{
    if (!s || !s->active || len <= 0 || ma_engine_is_shutdown()) return;

    stream_mutex_lock(&s->decodeMtx);

    /* Re-check active after acquiring lock */
    if (!s->active) {
        stream_mutex_unlock(&s->decodeMtx);
        return;
    }

    s->bytesReceived += len;
    s->pushCount++;

    /* Feed raw MP3 bytes to mpg123 */
    int ret = mpg123_feed(s->mh, data, (size_t)len);
    if (ret != MPG123_OK) {
        fprintf(stderr, "[MUSIC] mpg123_feed error: %d\n", ret);
        fflush(stderr);
        stream_mutex_unlock(&s->decodeMtx);
        return;
    }

    /* If format not yet known, try to detect it */
    if (!s->formatKnown) {
        /* Try a zero-byte read to trigger format detection */
        size_t done = 0;
        float tmpBuf[4096];
        ret = mpg123_read(s->mh, tmpBuf, sizeof(tmpBuf), &done);

        if (ret == MPG123_NEW_FORMAT || (ret == MPG123_OK && done > 0)) {
            long rate;
            int ch, enc;
            if (mpg123_getformat(s->mh, &rate, &ch, &enc) == MPG123_OK) {
                s->sampleRate  = (int)rate;
                s->channels    = ch;
                s->formatKnown = 1;

                if (ma_pcm_rb_init(ma_format_f32, (ma_uint32)ch,
                                   PCM_BUF_FRAMES, NULL, NULL, &s->pcmRB) == MA_SUCCESS) {
                    s->pcmRBReady = 1;
                }
                fprintf(stderr, "[MUSIC] Stream format: %d Hz, %d ch, enc=0x%x\n",
                        (int)rate, ch, enc);
                fflush(stderr);

                /* If we got decoded data in tmpBuf, write it to ring buffer */
                if (done > 0 && s->pcmRBReady) {
                    int frames = (int)(done / (sizeof(float) * ch));
                    int off = 0, rem = frames;
                    while (rem > 0) {
                        ma_uint32 f = (ma_uint32)rem;
                        void* pBuf;
                        if (ma_pcm_rb_acquire_write(&s->pcmRB, &f, &pBuf) != MA_SUCCESS
                            || f == 0) break;
                        memcpy(pBuf, tmpBuf + off * ch, (size_t)f * ch * sizeof(float));
                        ma_pcm_rb_commit_write(&s->pcmRB, f);
                        off += f; rem -= f;
                    }
                    s->totalFramesDecoded += off;
                    s->framesProduced += off;
                }
            }
        }
    }

    /* Drain all available decoded PCM into ring buffer */
    if (s->pcmRBReady) {
        drain_decoded(s);
    }

    stream_mutex_unlock(&s->decodeMtx);
}

void stream_source_stop(StreamSource* s)
{
    if (s) s->active = 0;
}

void stream_source_destroy(StreamSource* s)
{
    if (!s) return;
    s->active = 0;
    stream_mutex_destroy(&s->decodeMtx);
    if (s->mh) {
        mpg123_close(s->mh);
        mpg123_delete(s->mh);
        s->mh = NULL;
    }
    if (s->pcmRBReady) {
        ma_pcm_rb_uninit(&s->pcmRB);
        s->pcmRBReady = 0;
    }
    ma_data_source_uninit(&s->base);
    free(s);
}

ma_result stream_sound_init(ma_engine* pEngine, StreamSource* pSrc, ma_sound* pSound)
{
    if (!pEngine || !pSrc || !pSound || ma_engine_is_shutdown()) return MA_ERROR;
    if (!pSrc->active) return MA_ERROR;
    return ma_sound_init_from_data_source(pEngine, (ma_data_source*)pSrc,
                                          MA_SOUND_FLAG_NO_PITCH | MA_SOUND_FLAG_NO_SPATIALIZATION,
                                          NULL, pSound);
}
