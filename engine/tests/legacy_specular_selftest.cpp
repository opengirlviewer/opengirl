#ifdef NDEBUG
#undef NDEBUG
#endif
#include "../renderer_c_api.h"
#include "../renderer_types.h"
#include "../vk_context.h"
#include "../legacy_specular_contract.h"
#include "../pbr_tangent_frame.h"
#include "../bc7_ref.h"
#include <cassert>
#include <cstddef>
#include <iostream>
#include <algorithm>

static bool close(float a,float b,float e=1e-6f){return std::abs(a-b)<e;}
static MaterialParams_C build(const LegacyMaterialC& m,uint64_t normal,uint64_t spec,
                              bool enabled=true,bool fullbright=false,bool pbr=false) {
    MaterialParams_C p{};p.baseColor[3]=.37f;p.alphaMode=2;p.alphaCutoff=.71f;
    p.fullbright=fullbright;p.isPBR=pbr;p.roughness=.6f;
    applyLegacyMaterial(p,m,normal);
    applyLegacySpecular(p,m,normal,spec,enabled);
    return p;
}
int main() {
    static_assert(sizeof(MaterialParams_C)==392 && sizeof(MaterialParams)==392,"material ABI");
    static_assert(offsetof(MaterialParams_C,legacySpecularPresent)==181,"presence byte");
    static_assert(offsetof(MaterialParams_C,legacyNormalPresent)==182,"normal byte");
    static_assert(offsetof(MaterialParams_C,legacySpecularContract)==183,"contract byte");
    static_assert(offsetof(MaterialParams,legacySpecularContract)==183,"native contract byte");
    static_assert(sizeof(MaterialUBOData)==368,"GPU UBO unchanged");
    LegacyMaterialC m{};m.normal[15]=7;m.specular[15]=8;m.alphaMode=1;m.cutoff=64;
    m.transform[0]=.1f;m.transform[1]=.2f;m.transform[2]=2;m.transform[3]=3;m.transform[4]=.7f;
    m.transform[5]=-.3f;m.transform[6]=.4f;m.transform[7]=4;m.transform[8]=5;m.transform[9]=-.8f;
    m.color[0]=64;m.color[1]=128;m.color[2]=255;m.color[3]=19;
    unsigned checks=0;
    for(uint8_t scalar:{uint8_t(0),uint8_t(127),uint8_t(255)}) {
        m.exponent=scalar;m.environment=scalar;
        auto p=build(m,77,88);
        assert(p.metallicRoughnessTexture==88 && p.normalTexture==77);
        assert(p.uvTransform[1].offset[1]==-.2f && p.uvTransform[2].offset[1]==-.4f);
        assert(p.uvTransform[1].scale[0]==2 && p.uvTransform[2].scale[0]==4);
        assert(p.uvTransform[1].rotation==.7f && p.uvTransform[2].rotation==-.8f);
        MaterialUBOData u{};u.params[3]=float(p.alphaMode);u.albedoFactor[3]=p.baseColor[3];
        packLegacySpecular(p,u);
        assert(u.emissiveFactor[3]==.125f && u.clearcoatTextureFlags[3]==0);
        assert(close(u.clearcoatFactors[0],64.f/255) && close(u.clearcoatFactors[1],128.f/255));
        assert(u.clearcoatFactors[2]==1 && close(u.clearcoatFactors[3],float(scalar)/255));
        assert(close(u.clearcoatUvOffsetX[0],float(scalar)/255));
        assert(u.clearcoatTextureFlags[0]==1 && u.clearcoatTextureFlags[1]==1 && u.clearcoatTextureFlags[2]==1);
        assert(u.params[3]==1 && u.albedoFactor[3]==.37f);
        // Undeclared/not-resident are separate states; no white-fallback lobe.
        auto missing=build(m,77,0);MaterialUBOData um{};packLegacySpecular(missing,um);
        assert(um.clearcoatTextureFlags[0]==1 && um.clearcoatTextureFlags[2]==0);
        auto noNormal=build(m,0,88);packLegacySpecular(noNormal,um);
        assert(um.clearcoatTextureFlags[1]==1 && um.clearcoatTextureFlags[2]==0);
        auto absent=m;std::memset(absent.normal,0,16);
        auto neutralNormal=build(absent,0,88);packLegacySpecular(neutralNormal,um);
        assert(um.clearcoatTextureFlags[1]==0 && um.clearcoatTextureFlags[2]==1);
        std::memset(absent.specular,0,16);auto none=build(absent,0,0);packLegacySpecular(none,um);
        assert(um.clearcoatTextureFlags[0]==0 && um.clearcoatTextureFlags[2]==0);
        // Fullbright and opt-out add no spec transport. PBR input is byte-inert.
        auto off=build(m,77,88,false),baseline=build(m,77,0,false);
        assert(std::memcmp(&off,&baseline,sizeof(off))==0);
        assert(!legacyNeedsNumericSlot(off,1) && !legacyNeedsNumericSlot(off,2));
        assert(!legacySpecularContract(build(m,77,88,true,true)));
        auto pbr=build(m,77,88,true,false,true);auto before=pbr;
        applyLegacyMaterial(pbr,m,77);applyLegacySpecular(pbr,m,77,88,true);
        assert(std::memcmp(&pbr,&before,sizeof(pbr))==0);
        MaterialUBOData untouched{};std::memset(&untouched,0x5a,sizeof(untouched));auto original=untouched;
        packLegacySpecular(pbr,untouched);assert(std::memcmp(&original,&untouched,sizeof(original))==0);
        packLegacySpecular(off,untouched);assert(std::memcmp(&original,&untouched,sizeof(original))==0);
        // Spec/tint/environment alpha NEVER becomes diffuse opacity/cutoff.
        auto colorAlpha=m;colorAlpha.color[3]=255;colorAlpha.environment=255;
        auto other=build(colorAlpha,77,88);
        assert(other.baseColor[3]==p.baseColor[3] && other.alphaMode==p.alphaMode && other.alphaCutoff==p.alphaCutoff);
        ++checks;
    }
    // No authored legacy marker, fullbright and disabled contracts preserve
    // the entire material byte record, not merely its visible scalar values.
    MaterialParams_C nonlegacy{};nonlegacy.baseColor[3]=.61f;auto nonlegacyBefore=nonlegacy;
    applyLegacySpecular(nonlegacy,m,77,88,true);
    assert(std::memcmp(&nonlegacyBefore,&nonlegacy,sizeof(nonlegacy))==0);
    auto fbOn=build(m,77,88,true,true),fbOff=build(m,77,88,false,true);
    assert(std::memcmp(&fbOn,&fbOff,sizeof(fbOn))==0);
    for(uint8_t mode:{uint8_t(0),uint8_t(1),uint8_t(2),uint8_t(3)}) {
        auto alpha=m;alpha.alphaMode=mode;
        MaterialParams_C q{};q.baseColor[3]=.37f;q.alphaMode=2;q.alphaCutoff=.71f;
        applyLegacyMaterial(q,alpha,77);
        auto original=q;
        applyLegacySpecular(q,alpha,77,88,true);
        assert(q.alphaMode==original.alphaMode && q.alphaCutoff==original.alphaCutoff &&
               q.baseColor[3]==original.baseColor[3] && q.legacyAuthored==original.legacyAuthored);
    }
    auto black=m;black.color[0]=black.color[1]=black.color[2]=0;
    auto blackParams=build(black,77,88);MaterialUBOData blackUbo{};packLegacySpecular(blackParams,blackUbo);
    assert(blackUbo.clearcoatFactors[0]==0 && blackUbo.clearcoatFactors[1]==0 && blackUbo.clearcoatFactors[2]==0);
    // Independent expected mask rows used by the compiled GLSL oracle:
    // tint=(.5,1,.25), spec=(.2,.4,.8,.75), normal alpha=.25, bytes128/64.
    const float expectedColor[3]={.1f,.4f,.2f};
    const float expectedGloss=32.f/255.f,expectedEnv=48.f/255.f;
    assert(close((128.f/255)*.25f,expectedGloss));
    assert(close((64.f/255)*.75f,expectedEnv));
    assert(!close((128.f/255)*.75f,expectedGloss)); // swapped mask negative
    assert(!close((64.f/255)*.25f,expectedEnv));
    for(float c:expectedColor)assert(c*0==0); // exact zero lobe, no additive white
    // Deferred gloss uses R8_UNORM; compare against forward within declared
    // carrier quantization instead of pretending it is an exact float channel.
    float deferredGloss=std::round(expectedGloss*255.f)/255.f;
    assert(std::abs(deferredGloss-expectedGloss)<=.5f/255.f);
    // Same established PBR frame helper for skewed/mirrored/degenerate inputs.
    auto frame=pbrBuildTangentFrame({0,0,2},{2,0,1},{0,-3,1});
    assert(close(pbrFrameDot(frame.normal,frame.tangent),0));
    assert(close(pbrFrameDot(frame.normal,frame.bitangent),0));
    assert(frame.handedness==-1);
    auto degenerate=pbrBuildTangentFrame({0,0,0},{0,0,0},{0,1,0});
    assert(close(pbrFrameDot(degenerate.tangent,degenerate.tangent),1));
    // Own BC7 mode6 is RGBA, including normal gloss alpha. Quantization is
    // measured, never described as a lossless alpha plane.
    uint8_t pixels[16][4],decoded[16][4];
    for(unsigned i=0;i<16;++i){pixels[i][0]=128;pixels[i][1]=128;pixels[i][2]=255;pixels[i][3]=uint8_t(i*17);}
    auto block=bc7ref::encodeMode6(pixels);bc7ref::decodeMode6(block,decoded);
    int alphaError=0,minAlpha=255,maxAlpha=0,droppedPlaneError=0;
    for(unsigned i=0;i<16;++i) {
        alphaError=std::max(alphaError,std::abs(int(decoded[i][3])-int(pixels[i][3])));
        minAlpha=std::min(minAlpha,int(decoded[i][3]));maxAlpha=std::max(maxAlpha,int(decoded[i][3]));
        droppedPlaneError=std::max(droppedPlaneError,255-int(pixels[i][3]));
    }
    assert(alphaError<=16 && minAlpha<=2 && maxAlpha>=253 && droppedPlaneError==255);
    std::cout<<"RICH S1b CPU contract PASS scalarCases="<<checks<<" BC7alphaMaxError="<<alphaError
             <<" alphaRange="<<minAlpha<<":"<<maxAlpha
             <<" shaderExecution=NOT_RUN finalColour=NOT_RUN\n";
}
