#pragma once
#include <stdint.h>
// JR_GAP reason21 additive payload schema1; existing data[0]=21,data[1]=captureId.
// No record/header size change. All failed predicates accumulate.
enum JRCaptureReject : uint64_t {
 JR_CR_IMAGES=1ull<<0, JR_CR_UNPREPARED=1ull<<1, JR_CR_DEVICE=1ull<<2,
 JR_CR_DEPTH_FORMAT=1ull<<3, JR_CR_SHADOW_FORMAT=1ull<<4, JR_CR_EXTENTS=1ull<<5,
 JR_CR_COLOR_FORMAT=1ull<<6, JR_CR_COLOR_ZERO=1ull<<7, JR_CR_DEPTH_ZERO=1ull<<8,
 JR_CR_SHADOW_ZERO=1ull<<9, JR_CR_ARITHMETIC=1ull<<10, JR_CR_CAPACITY=1ull<<11,
 JR_CR_NULL_IMAGE=1ull<<12
};
// data[2]=schema1,[3]=bits; [4..6]=actual color/depth/shadow formats;
// [7..12]=colorW,H/depthW,H/shadowW,H; [13..15]=four-byte plane sizes
// (UINT64_MAX means arithmetic overflow); [16]=slot capacity; [17..18]=image index/generation;
// [19..20]=actual/prepared devices; [21..23]=actual image handles;
// [24..25]=imagesValid/prepared; [26]=scene barrier aspects,[27]=scene copy aspect.
// [28..31]=0. command/generation identify actual rejected capture call where available.
