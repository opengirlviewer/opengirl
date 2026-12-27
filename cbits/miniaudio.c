/* Ogg Vorbis decoding (owner bug 2026-09-29, "world sounds don't play, only music"): every Second Life sound asset
 * is Ogg Vorbis, and miniaudio decodes Vorbis only when stb_vorbis is compiled into the same translation unit
 * (it keys on STB_VORBIS_INCLUDE_STB_VORBIS_H). Without it every sound load failed and was skipped silently, while
 * parcel music (MP3 via mpg123) still played. stb_vorbis v1.25 (public domain / MIT; nothings/stb @ 142a31d65),
 * vendored as cbits/stb_vorbis.c. This is the include order miniaudio documents: header first, then the
 * implementation of both. */
#define STB_VORBIS_HEADER_ONLY
#include "stb_vorbis.c"

/* Sounds are Ogg Vorbis only (Audio/SoundFile.hs) and music is decoded by mpg123, so miniaudio's own readers, which
 * it would try first on every sound file, stay out. */
#define MA_NO_WAV
#define MA_NO_FLAC
#define MA_NO_MP3
#define MINIAUDIO_IMPLEMENTATION
#include "miniaudio.h"

#undef STB_VORBIS_HEADER_ONLY
#include "stb_vorbis.c"

/* 1 when this build can decode Ogg Vorbis. The audio worker prints it at start ("[AudioWorker] Engine ready
 * (vorbis=1)") so a log shows whether world sounds can play at all. */
int ma_bridge_has_vorbis(void)
{
#ifdef MA_HAS_VORBIS
    return 1;
#else
    return 0;
#endif
}
