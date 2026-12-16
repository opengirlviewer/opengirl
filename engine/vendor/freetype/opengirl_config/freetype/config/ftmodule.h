/*
 * OPENGIRL (lane-ALPHA 2026-11-05): the FreeType modules this build compiles (engine/CMakeLists.txt,
 * target bgh-freetype). Replaces the upstream list (include/freetype/config/ftmodule.h, every module)
 * because this directory is ahead of the vendored include/ on the include path. TrueType outlines,
 * the SFNT tables (incl. COLR / CPAL colour layers) and the anti-aliasing rasterizer are all that the
 * colour-emoji font source (Segoe UI Emoji, overlay_system.cpp) needs.
 */

FT_USE_MODULE( FT_Driver_ClassRec, tt_driver_class )
FT_USE_MODULE( FT_Module_Class, sfnt_module_class )
FT_USE_MODULE( FT_Renderer_Class, ft_smooth_renderer_class )

/* EOF */
