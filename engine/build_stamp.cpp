#include "build_stamp.h"

// [LINEAGE] See build_stamp.h. This TU exists ONLY to carry the sha define, so
// that a re-stamp (new commit -> new -DBGH_GIT_SHA) dirties one object file
// instead of the whole engine library.
//
// The sha arrives as a BARE TOKEN (-DBGH_GIT_SHA=cb74624a), not a quoted
// string, and is stringified here. That deliberately sidesteps the
// backslash-quote escaping that -DFOO=\"...\" needs, which behaves differently
// across CMake generators / response files / shells and is a classic way to
// turn a provenance print into a build break. CMake sanitises the value to
// [0-9A-Za-z] before passing it, so it is always a valid preprocessing token.
//
// The fallback below makes the file compile stand-alone (no CMake, no -D) —
// "unknown" is the honest answer for an unstamped build.
#ifndef BGH_GIT_SHA
#define BGH_GIT_SHA unknown
#endif

#define BGH_STAMP_STR2(x) #x
#define BGH_STAMP_STR(x) BGH_STAMP_STR2(x)

const char* bghGitSha() {
    return BGH_STAMP_STR(BGH_GIT_SHA);
}
