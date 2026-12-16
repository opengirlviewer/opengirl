// RICH S1b tagged contract. No diffuse-alpha input, no opacity output.
// Specular RGB is declared linear reflectance, sampled UNDILATED from the
// numeric companion; normal A is gloss, specular A is environment.
// Negative half-float tag bands carry an authored emission mask without
// changing MRT/descriptor layouts: [-5,-4] specular, [-3,-2] scalar legacy.
// Zero/ordinary legacy, PBR and fullbright keep their old tags byte-for-byte.
bool legacySpecularMaterial(float tag) {
    return (tag > 0.12 && tag < 0.13) || (tag >= -5.0 && tag <= -4.0);
}
float legacyEmissionTag(float tag,float alpha) {
    return -(legacySpecularMaterial(tag)?4.0:2.0)-clamp(alpha,0.0,1.0);
}
float legacyEmissionMask(float tag) {
    if(tag >= -5.0 && tag <= -4.0)return clamp(-tag-4.0,0.0,1.0);
    if(tag >= -3.0 && tag <= -2.0)return clamp(-tag-2.0,0.0,1.0);
    return 0.0;
}
struct LegacySpecular {
    vec3 color;
    float gloss;
    float environment;
};
LegacySpecular legacySpecularInputs(vec4 tintGloss, float environment,
                                    vec3 presenceReady, vec4 normalRGBA, vec4 specRGBA) {
    LegacySpecular value;
    value.color=vec3(0.0);value.gloss=0.0;value.environment=0.0;
    if(presenceReady.x > 0.5 && presenceReady.z > 0.5) {
        value.color=specRGBA.rgb*tintGloss.rgb;
        value.gloss=tintGloss.a*(presenceReady.y > 0.5 ? normalRGBA.a:1.0);
        value.environment=environment*specRGBA.a;
    }
    return value;
}
float legacySpecularRoughness(float gloss) {
    // Declared modern mapping, not an unobserved material default. The floor
    // is the existing GGX numerical bound; scalar zero still has ZERO lobe gain.
    return max(1.0-clamp(gloss,0.0,1.0),0.04);
}
vec3 legacyDirectSpecular(LegacySpecular material,float D,float G,float nv,float nl) {
    // No Schlick white grazing term or implicit dielectric F0 on this path.
    return material.color*material.gloss*(D*G/max(4.0*nv*nl,0.001));
}
vec3 legacyEnvironmentSpecular(LegacySpecular material,vec3 actualRadiance,bool available) {
    return available ? actualRadiance*material.color*material.environment:vec3(0.0);
}
