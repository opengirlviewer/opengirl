/* dll_stubs.cpp — No-op stubs for symbols referenced by the engine
 * that come from the shim/bridge layer (not needed for standalone DLL use).
 */

// vk_engine.cpp cleanup() calls this to shut down the bridge
void llrenderBridgeShutdown() {}
