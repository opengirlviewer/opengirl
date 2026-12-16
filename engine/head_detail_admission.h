#ifndef HEAD_DETAIL_ADMISSION_H
#define HEAD_DETAIL_ADMISSION_H

/* Mission 44d post-classifier policy.
 *
 * PIN_RENDER at the production call site; pure POD policy here. The protected
 * visibility classifier supplies systemHeadDetail/currentOutfitMeshHead before
 * this function is called. A still-sheltered mesh head is equivalent outfit
 * evidence during an arrival: the system beard/brow class is not admitted for
 * even one frame while the destination mesh-head record catches up.
 *
 * M28 keeps first claim on its established donor rows. With no current or
 * sheltered mesh head (the genuinely classic case), the system detail keeps
 * its existing draw behavior. */
static inline bool headDetailShouldSuppress(
    bool featureEnabled,
    bool systemHeadDetail,
    bool m28Donor,
    bool currentOutfitMeshHead,
    bool shelteredOutfitMeshHead) noexcept
{
    return featureEnabled
        && systemHeadDetail
        && !m28Donor
        && (currentOutfitMeshHead || shelteredOutfitMeshHead);
}

#endif /* HEAD_DETAIL_ADMISSION_H */
