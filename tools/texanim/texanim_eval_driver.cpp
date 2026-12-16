// texanim_eval_driver.cpp - lane D: stdin/stdout driver for engine/texanim_eval.h, used ONLY by
// tools/texanim/texanim_diff.py to compare the engine evaluator against the independent Python oracle.
// Input lines: <block hex32> <d> <ox> <oy> <sx> <sy> <rot> <khr 0|1>. Output: <ox> <oy> <sx> <sy> <rot>.
#include "texanim_eval.h"
#include <cstdio>
#include <cstring>
int main() {
    char hex[64]; double d; float ox, oy, sx, sy, rot; int khr;
    while (std::scanf("%63s %lf %f %f %f %f %f %d", hex, &d, &ox, &oy, &sx, &sy, &rot, &khr) == 8) {
        uint8_t b[16];
        for (int i = 0; i < 16; ++i) { unsigned v; std::sscanf(hex + 2 * i, "%2x", &v); b[i] = uint8_t(v); }
        texanim::Block blk;
        if (!texanim::decode(b, 16, blk)) { std::printf("REJECT\n"); continue; }
        texanim::UV o; o.offset[0] = ox; o.offset[1] = oy; o.scale[0] = sx; o.scale[1] = sy; o.rotation = rot;
        const texanim::UV u = texanim::apply(blk, texanim::evaluate(blk, d), o, khr != 0);
        std::printf("%.9g %.9g %.9g %.9g %.9g\n", u.offset[0], u.offset[1], u.scale[0], u.scale[1], u.rotation);
    }
    return 0;
}
