/* opj_config.h — generated-file stand-in for the vendored OpenJPEG public header.
 *
 * Upstream, this file is produced by OpenJPEG's CMake from opj_config.h.cm.in.
 * openjpeg.h includes it for the version macros ONLY (it is included after the
 * OPJ_* typedefs and is not used for anything ABI-relevant in the public API).
 * Rather than vendor OpenJPEG's whole build system to generate three defines,
 * this file supplies them directly.
 *
 * THESE MUST MATCH THE openjp2.dll WE LINK AGAINST. Verified 2026-07-26: the
 * repo's openjp2.dll reports version string "2.5.3", and engine/vendor/openjpeg/
 * openjpeg.h is the v2.5.3 tag from https://github.com/uclouvain/openjpeg.
 * If the DLL is ever updated, re-fetch openjpeg.h at the matching tag and bump
 * these — a header/DLL mismatch on opj_image_comp_t would corrupt every decode
 * silently, which is exactly the failure mode the hand-transcribed Haskell
 * offsets were one bad guess away from.
 */
#ifndef OPJ_CONFIG_H_INCLUDED
#define OPJ_CONFIG_H_INCLUDED

#define OPJ_VERSION_MAJOR 2
#define OPJ_VERSION_MINOR 5
#define OPJ_VERSION_BUILD 3

#endif /* OPJ_CONFIG_H_INCLUDED */
