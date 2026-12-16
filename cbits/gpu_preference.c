/* gpu_preference.c — declare opengirl a discrete-GPU application on hybrid-graphics
 * (Optimus / PowerXpress) laptops.
 *
 * Both vendors' drivers look for these exported globals in the process EXE (not a DLL)
 * at load time and route the application to the discrete adapter. Without them a
 * hybrid laptop with no MUX may present through the integrated adapter's slow path.
 * The symbols must live in the executable's own image, which is why this is a cabal
 * c-source of the `opengirl` executable and not part of sl-engine-dll.
 *
 * 2026-09-09: BoxName (Razer Blade 15 Base 2020, panel on Intel UHD, RTX 2060 renders)
 * measured 170-300 ms present stalls on the cross-adapter path; the owner ruled out a
 * hardware workaround (HDMI dummy plug) — this is the standard software declaration.
 */
#ifdef _WIN32
/* no windows.h: the drivers read raw 32-bit globals by exported name */
__declspec(dllexport) unsigned long NvOptimusEnablement = 0x00000001;
__declspec(dllexport) int AmdPowerXpressRequestHighPerformance = 1;
#else
int opengirl_gpu_preference_unused = 0;
#endif
