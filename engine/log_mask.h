#pragma once
#include <cstdint>
#include <cstdio>
#include <string>

/* Log masks for the plain log (stdout / stderr), which is what a person attaches to a public bug report.
 * A resident's UUID and the Windows user folder never reach it.
 *
 * bgLogTag: four hex digits, the low 16 bits of FNV-1a (32-bit) over the lower-cased text. The Haskell side
 * (Viewer.LaunchManifest.logTag) computes the same value, so one avatar keeps one tag in both logs; 16 bits
 * cannot be turned back into the key.
 *
 * bgMaskUserPath: the folder name after \Users\ (or /Users/, /home/), any case, either slash, becomes <user>;
 * a path without one comes back unchanged. */

inline std::string bgLogTag(const std::string& s) {
    uint32_t h = 2166136261u;
    for (unsigned char c : s) {
        if (c >= 'A' && c <= 'Z') c = static_cast<unsigned char>(c - 'A' + 'a');
        h ^= c;
        h *= 16777619u;
    }
    char out[5];
    std::snprintf(out, sizeof(out), "%04x", static_cast<unsigned>(h & 0xFFFFu));
    return out;
}

// A resident's UUID in its 36-character text form, as av#xxxx.
inline std::string bgMaskAvatarId(const std::string& uuid36) { return "av#" + bgLogTag(uuid36); }

inline std::string bgMaskUserPath(const std::string& p) {
    static const char* const kPrefixes[] = {"\\users\\", "\\users/", "/users\\", "/users/", "/home/"};
    std::string out;
    out.reserve(p.size());
    size_t i = 0;
    while (i < p.size()) {
        size_t matched = 0;
        for (const char* pre : kPrefixes) {
            size_t n = 0;
            while (pre[n] && i + n < p.size()) {
                char c = p[i + n];
                if (c >= 'A' && c <= 'Z') c = static_cast<char>(c - 'A' + 'a');
                if (c != pre[n]) break;
                ++n;
            }
            if (!pre[n]) { matched = n; break; }
        }
        if (matched) {
            out.append(p, i, matched);
            out += "<user>";
            i += matched;
            while (i < p.size() && p[i] != '\\' && p[i] != '/') ++i;
        } else {
            out += p[i++];
        }
    }
    return out;
}
