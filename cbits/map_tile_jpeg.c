/* The decoder behind World Map tiles (src/Viewer/MapTile.hs). Tiles come from a server, so this is the JPEG half of
 * stb_image and nothing else: no other picture format is compiled here, and a header that says more than 512 x 512 is
 * refused before any memory is taken. All of stb is static in this file; the engine has its own copy in its DLL. */
#define STB_IMAGE_IMPLEMENTATION
#define STB_IMAGE_STATIC
#define STBI_ONLY_JPEG
#define STBI_MAX_DIMENSIONS 512
#define STBI_NO_STDIO
#define STBI_NO_LINEAR
#define STBI_NO_FAILURE_STRINGS
#define STBI_NO_THREAD_LOCALS
/* No assert(): a damaged file is a failed tile, never the end of the viewer. The decoder checks its indexes itself. */
#define STBI_ASSERT(x) ((void)0)
#include "../engine/vendor/stb/stb_image.h"

/* The picture as RGBA, or NULL. It goes back through og_map_tile_free. */
unsigned char *og_map_tile_decode(const char *jpg, int len, int *w, int *h)
{
    int channels;
    return stbi_load_from_memory((const stbi_uc *)jpg, len, w, h, &channels, 4);
}

void og_map_tile_free(unsigned char *rgba)
{
    stbi_image_free(rgba);
}
