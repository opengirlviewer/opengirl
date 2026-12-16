// Unspecialized modules retain the original computation. Production opts in
// unless OPENGIRL_PBR_CLEARCOAT_FASTPATH=0. Nonzero layers run unchanged.
layout(constant_id=32) const bool pbrSkipZeroClearcoat = false;
bool pbrEvaluateClearcoat(float factor) {
 return !pbrSkipZeroClearcoat || factor != 0.0;
}
