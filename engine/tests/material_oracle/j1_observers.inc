// Validation-only additions. These exports do not exist in baseline e7.
ORACLE_API int oracle_uuids_v2(const uint8_t* uuid,uint32_t schema,
                              uint8_t* out,uint32_t capacity) {
    constexpr uint32_t bytes=10*16;
    if(schema!=material_oracle::tableSchema)return -1;
    if(capacity<bytes)return -2;
    if(!uuid||!out)return -3;
    UUID128 key;std::memcpy(key.d,uuid,16);
    auto it=g_gltfMatTable.find(key);if(it==g_gltfMatTable.end())return 0;
    const auto& e=it->second;
    const uint8_t* channels[10]={e.baseColorTex.d,e.core.normalTex,
        e.core.metallicRoughnessTex,e.core.occlusionTex,e.core.emissiveTex,
        e.core.clearcoatTex,e.core.clearcoatRoughnessTex,e.core.clearcoatNormalTex,
        e.core.transmissionTex,e.core.thicknessTex};
    for(unsigned slot=0;slot<10;++slot)std::memcpy(out+slot*16,channels[slot],16);
    return bytes;
}
// Read the actual C ABI member fields after the production Haskell Storable poke.
// Separate typed arrays preserve all64 handle bits; no float conversion of handles.
// Input length is bytes; output capacities are elements of the stated type.
ORACLE_API int oracle_added_storable_v1(const MaterialParams_C* input,uint32_t bytes,
    uint64_t* handles,uint32_t handleCapacity,float* values,uint32_t valueCapacity,
    uint8_t* flags,uint32_t flagCapacity) {
    if(bytes!=sizeof(MaterialParams_C))return -1;
    if(handleCapacity<5||valueCapacity<35||flagCapacity<18)return -2;
    if(!input||!handles||!values||!flags)return -3;
    const auto& c=*input;
    const uint64_t hs[5]={c.clearcoatTexture,c.clearcoatRoughnessTexture,
        c.clearcoatNormalTexture,c.transmissionTexture,c.thicknessTexture};
    const float scalars[10]={c.clearcoatFactor,c.clearcoatRoughness,c.clearcoatNormalScale,
        c.transmissionFactor,c.thicknessFactor,c.attenuationDistance,
        c.attenuationColor[0],c.attenuationColor[1],c.attenuationColor[2],c.ior};
    float fs[35];std::memcpy(fs,scalars,sizeof(scalars));unsigned k=10;
    const TextureTransform_C* transforms[5]={&c.clearcoatUvTransform[0],
        &c.clearcoatUvTransform[1],&c.clearcoatUvTransform[2],
        &c.transmissionUvTransform,&c.thicknessUvTransform};
    for(const auto* t:transforms){
        fs[k++]=t->offset[0];fs[k++]=t->offset[1];
        fs[k++]=t->scale[0];fs[k++]=t->scale[1];fs[k++]=t->rotation;
    }
    const uint8_t bs[18]={c.hasClearcoatTexture,c.hasClearcoatRoughnessTexture,
        c.hasClearcoatNormalTexture,c.clearcoat,
        c.clearcoatUvTransformIsKHR[0],c.clearcoatUvTransformIsKHR[1],c.clearcoatUvTransformIsKHR[2],
        c.clearcoatSamplerCodes[0],c.clearcoatSamplerCodes[1],c.clearcoatSamplerCodes[2],
        c.hasTransmissionTexture,c.hasThicknessTexture,c.transmission,c.volume,
        c.transmissionUvTransformIsKHR,c.thicknessUvTransformIsKHR,
        c.transmissionSamplerCode,c.thicknessSamplerCode};
    std::memcpy(handles,hs,sizeof(hs));std::memcpy(values,fs,sizeof(fs));std::memcpy(flags,bs,sizeof(bs));
    return 1;
}
