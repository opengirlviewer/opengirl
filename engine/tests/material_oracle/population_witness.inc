#include <limits>
// Validation only. Runs without Renderer_Init: observe accounting, not GPU output.
// Each case runs in its own process so cached pbrEnabled() observes the supplied env.
ORACLE_API void oracle_population_case(int scenario, uint64_t out[6]) {
    uint8_t materialID[16]{}, textureID[16]{}, empty[16]{};
    materialID[15]=91; textureID[15]=92;
    float factors[21]={1,0,0,1,0,1,1,1,0,0,0,0,0,1,0,0,
                       std::numeric_limits<float>::infinity(),1,1,1,1.5f};
    float transforms[50]{}; uint8_t samplers[10]{};
    for(int i=0;i<10;i++) { transforms[i*5+3]=1; transforms[i*5+4]=1; }
    if(scenario!=2)
        scene_set_gltf_material_v2(materialID,scenario==1?textureID:empty,
            empty,empty,empty,empty,empty,empty,empty,empty,empty,
            factors,transforms,samplers,0,0,.5f,0,0,0,0,0);
    CSceneObject obj{}; obj.localId=1; obj.pcode=9;
    obj.parentId=scenario==3?2:0;
    obj.renderMaterialCount=1; obj.renderMaterialFaces[0]=0;
    memcpy(obj.renderMaterialUUIDs[0],materialID,16);
    obj.texIdCount=1; memcpy(obj.textureIDs[0],textureID,16);
    if(scenario==6) {obj.gltfOverrideCount=1; obj.gltfOverrideFaces[0]=0; memcpy(obj.gltfOverrideUUIDs[0],textureID,16);}
    g_a1Capture=scenario==4;
    uint8_t selected[16]{}, has=0,was=0,source=0;float transform[5]{};
    const GltfMatC* core=nullptr;
    getFaceTextureUUID(obj,0,selected,&has,transform,&was,&source,scenario==5?nullptr:&core);
    // No GPU: Renderer_CreateMaterial safely returns invalid without an engine.
    // The actual production mint-attempt counter is incremented before that call.
    if(core && obj.parentId==0 && !g_a1Capture) {
        CTextureEntry te{};te.colorR=te.colorG=te.colorB=te.colorA=1;te.scaleS=te.scaleT=1;
        getOrCreateMaterial(selected,&te,false,false,false,has,transform,false,core);
    }
    out[0]=g_pbrSeenTotal.load();out[1]=g_pbrActiveTotal.load();out[2]=g_pbrFallbackTotal.load();
    out[3]=source;out[4]=core?1:0;out[5]=was;
}
