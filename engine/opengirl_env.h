/* opengirl_env.h - [NAME-SCRUB 2026-12-16] the project was renamed to OpenGirl.
 *
 * Every setting is read under its OPENGIRL_* name. og_getenv() is getenv() plus one fallback:
 * when an OPENGIRL_* name is unset or empty it returns the value of the same name under the pre-rename
 * prefix, so an existing setup keeps working. The new name wins when both are set. Any other
 * name behaves exactly like getenv().
 *
 * Needed in C/C++ even though the Haskell side copies old names to new ones at startup
 * (src/OpenGirl/Env.hs): on Windows the C runtime keeps its own copy of the environment, taken
 * when the process starts, which that copy does not reach, and file-scope statics in the engine
 * DLL read settings before any Haskell code runs.
 *
 * OPENGIRL_ENV_LEGACY_PREFIX is the one place this header spells the old prefix
 * (tools/name_scrub/ALLOW_LIST.md). C and C++. */
#ifndef OPENGIRL_ENV_H
#define OPENGIRL_ENV_H

#include <stdlib.h>
#include <string.h>

#define OPENGIRL_ENV_PREFIX "OPENGIRL_"
#define OPENGIRL_ENV_LEGACY_PREFIX "BABYGIRL_"
/* The pre-rename leaf of the per-user folder (%LOCALAPPDATA%\<it>, %USERPROFILE%\.<it>): read when
 * only it exists (Envy, 2026-12-15). Windows folder names ignore case. */
#define OPENGIRL_LEGACY_USER_DIR "babygirl"

/* The pre-rename spelling of an OPENGIRL_* name in buf (NUL-terminated); 0 when name is not an
 * OPENGIRL_* name or does not fit. */
static inline int og_env_legacy_name(const char* name, char* buf, size_t cap) {
    size_t n;
    if (!name || strncmp(name, OPENGIRL_ENV_PREFIX, 9) != 0) return 0;
    n = strlen(name);
    if (n + 1 > cap) return 0;
    memcpy(buf, OPENGIRL_ENV_LEGACY_PREFIX, 9);
    memcpy(buf + 9, name + 9, n - 9 + 1);
    return 1;
}

/* getenv() with the pre-rename fallback for OPENGIRL_* names (see the header comment). */
static inline char* og_getenv(const char* name) {
    char legacy[256];
    char* v = getenv(name);
    char* old;
    if (v && v[0]) return v;
    if (!og_env_legacy_name(name, legacy, sizeof legacy)) return v;
    old = getenv(legacy);
    return (old && old[0]) ? old : v;
}

#endif /* OPENGIRL_ENV_H */
