#ifndef OPENGIRL_PBR_EMISSIVE_GLSL
#define OPENGIRL_PBR_EMISSIVE_GLSL

vec3 pbrApplyEmissiveKnee(vec3 emissive) {
    const float threshold = 0.75;
    const float cap = 1.35;
    float peak = max(emissive.r, max(emissive.g, emissive.b));
    if (peak > threshold) {
        float range = cap - threshold;
        float compressed = threshold
            + range * (peak - threshold) / ((peak - threshold) + range);
        emissive *= compressed / peak;
    }
    return emissive;
}

vec3 pbrComposeLitEmission(vec3 directLight, vec3 ambientLight,
                           vec3 emissiveLinear) {
    return directLight + ambientLight + pbrApplyEmissiveKnee(emissiveLinear);
}

#endif
