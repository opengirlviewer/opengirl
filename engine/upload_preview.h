/* Picture maker for the mesh upload window: draws a model into plain RGBA8 memory on the CPU.
 *
 * It never touches Vulkan, the main renderer or its threads. Every pointer belongs to the caller and must stay
 * valid until the call returns; nothing is kept between calls except the scale figure, which is made once.
 *
 * Axes: metres, Z up. Looking from the front means looking along +Y (Blender's front view).
 * V = 0 is the bottom row of a picture; the picture bytes themselves are stored top row first.
 */
#ifndef OPENGIRL_UPLOAD_PREVIEW_H
#define OPENGIRL_UPLOAD_PREVIEW_H

#include <stdint.h>

#if defined(_WIN32) && defined(RENDERER_DLL_EXPORT)
#  define UPLOAD_PREVIEW_API __declspec(dllexport)
#else
#  define UPLOAD_PREVIEW_API
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* Results. Zero is good, everything below zero means nothing usable was drawn. */
enum {
    UPLOAD_PREVIEW_OK            = 0,
    UPLOAD_PREVIEW_BAD_ARGUMENT  = -1, /* null pointer, size or count outside its limits */
    UPLOAD_PREVIEW_BAD_INDEX     = -2, /* a triangle names a vertex that does not exist */
    UPLOAD_PREVIEW_BAD_MATERIAL  = -3, /* a part names a material that does not exist, or a picture has a bad size */
    UPLOAD_PREVIEW_CANCELLED     = -4,
    UPLOAD_PREVIEW_NO_MEMORY     = -5,
    UPLOAD_PREVIEW_BAD_PICTURE   = -6, /* no PNG or JPEG of that size, a mistake in it, or it takes far too long to read */
    UPLOAD_PREVIEW_TOO_HEAVY     = -7  /* seen from there, so many triangles lie over each other that the lists of the tiles would fill the memory */
};

/* UploadPreviewView.flags */
enum {
    UPLOAD_PREVIEW_FIGURE     = 1,   /* the 1.9 m scale figure beside the model */
    UPLOAD_PREVIEW_GROUND     = 2,   /* floor grid and shadow */
    UPLOAD_PREVIEW_WIRE       = 4,   /* triangle edges */
    UPLOAD_PREVIEW_DENSITY    = 8,   /* colours that show where the triangles are */
    UPLOAD_PREVIEW_INSIDE_OUT = 16,  /* every back of a face that can be seen, in a warning colour */
    UPLOAD_PREVIEW_CUTOUT     = 32,  /* see-through background, alpha = how much of the pixel is covered */
    UPLOAD_PREVIEW_TEST_NO_DEPTH = 1 << 30 /* for the selftest only: the last triangle wins */
};

typedef struct UploadPreviewPart {
    const float*    positions;     /*   0: 3 per vertex */
    const float*    normals;       /*   8: 3 per vertex, or null */
    const float*    uvs;           /*  16: 2 per vertex, or null */
    const uint32_t* indices;       /*  24: 3 per triangle */
    int64_t         vertexCount;   /*  32 */
    int64_t         triangleCount; /*  40 */
    double          world[12];     /*  48: 3 x 4, row by row; a mirrored matrix is fine */
    int32_t         material;      /* 144: -1 = none */
    int32_t         overlay;       /* 148: 1 = drawn see-through over everything else (the physics shape), blue or in its material's base colour */
} UploadPreviewPart;               /* 152 bytes */

typedef struct UploadPreviewMaterial {
    const uint8_t* picture;        /*  0: RGBA8, top row first, or null */
    int32_t        pictureWidth;   /*  8 */
    int32_t        pictureHeight;  /* 12 */
    float          baseColour[4];  /* 16: linear */
    float          emissive[3];    /* 32: linear */
    float          metallic;       /* 44 */
    float          roughness;      /* 48 */
    float          alphaCutoff;    /* 52 */
    int32_t        alphaMode;      /* 56: 0 solid, 1 cut out at alphaCutoff, 2 see-through */
    int32_t        doubleSided;    /* 60 */
} UploadPreviewMaterial;           /* 64 bytes */

typedef struct UploadPreviewView {
    double  yaw;                   /*  0: radians; 0 = from the front, a quarter turn = from +X */
    double  pitch;                 /*  8: radians, up is positive */
    double  distance;              /* 16: metres from the eye to the target */
    double  target[3];             /* 24 */
    double  fieldOfView;           /* 48: top to bottom, radians */
    double  focalPixels;           /* 56: above 0 it replaces fieldOfView: pixels for 1 m seen from 1 m away */
    int32_t width;                 /* 64 */
    int32_t height;                /* 68 */
    int32_t samples;               /* 72: 4 at rest, 1 while the user drags */
    int32_t threads;               /* 76 */
    int32_t flags;                 /* 80 */
    int32_t reserved;              /* 84 */
} UploadPreviewView;               /* 88 bytes */

typedef struct UploadPreviewStats {
    double  totalMs;
    double  prepareMs;             /* checks, vertices, smaller pictures */
    double  lightMs;               /* shadow maps */
    double  sortMs;                /* triangles into tiles */
    double  drawMs;                /* tiles */
    int64_t trianglesSeen;         /* in front of the camera and facing it */
    int64_t trianglesSkipped;      /* broken positions */
    double  low[3], high[3];       /* the model's box in world space (upright box turned with the view) */
} UploadPreviewStats;

/* Draws one picture. rgba holds width * height * 4 bytes. cancel may be null; the call ends early once it is not 0. */
UPLOAD_PREVIEW_API int upload_preview_draw(const UploadPreviewPart* parts, int32_t partCount,
                                           const UploadPreviewMaterial* materials, int32_t materialCount,
                                           const UploadPreviewView* view, const volatile int32_t* cancel,
                                           uint8_t* rgba, int64_t rgbaBytes, UploadPreviewStats* stats);

/* Moves view->target and view->distance so the model (and the figure, when its flag is set) fills the picture. */
UPLOAD_PREVIEW_API int upload_preview_fit(const UploadPreviewPart* parts, int32_t partCount, UploadPreviewView* view);

/* Reads a PNG or JPEG out of a model file, which somebody else may have made. width and height are what the caller has
 * found in its header; at most 4096 x 4096 pixels and 128 MB. rgba holds width * height * 4 bytes, the top row first, and
 * is only written when all went well. cancel may be null; the call ends early once it is not 0. */
UPLOAD_PREVIEW_API int upload_preview_read_picture(const uint8_t* bytes, int64_t length, int32_t width, int32_t height,
                                                   const volatile int32_t* cancel, uint8_t* rgba, int64_t rgbaBytes);

#ifdef __cplusplus
}
#endif

#endif
