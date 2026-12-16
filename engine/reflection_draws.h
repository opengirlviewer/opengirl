#pragma once
#include "draw_builder.h"
#include <array>
#include "reflection_demand_api.h"
#include <vector>
namespace rp977 {
enum DrawGap : uint32_t { SnapshotCapacity=1,SourceChanged=2,ParentUnavailable=4,TextureUnavailable=8,GeometryUnavailable=16,DrawCapacity=32,MaterialUnavailable=64,InvalidGeometry=128,ConflictingBuild=256 };
// Private bounded coverage of actual production decisions, not authored completeness.
struct CoverageRow {
 uint64_t ticket=0,scene=0,transform=0;
 uint32_t cubeFace=0,localID=0,materialFace=0,kind=0,reason=0,lod=0;
 uint8_t object[16]{},asset[16]{};
 uint64_t vb=0,ib=0,material=0;
 uint32_t first=0,count=0;
};
static_assert(sizeof(CoverageRow)==112,"private resident coverage");

struct AtlasDraw {
 uint32_t cubeFace=0,drawIndex=0,localID=0,materialFace=0,cell=0;
 uint32_t sizeX=4,sizeY=4;int32_t addressedFace=-1;
 uint8_t uuid[16]{};
 uint64_t epoch=0,revision=0,base=0;
};
struct DrawFaces {
 static constexpr uint32_t MaxAtlasDraws=6144;
 std::vector<AtlasDraw> atlas;
 uint64_t animationLife=0,animationPhase=0;

 static constexpr uint32_t MaxCoverage=32768;
 std::vector<CoverageRow> coverage;

 static constexpr uint32_t MaxObjects=65536,MaxDrawsPerFace=65536;
 std::array<std::vector<DrawCommand_C>,6> faces;
 uint64_t sceneGeneration=0,transformGeneration=0,preparationFrame=0;
 struct GapSite { uint32_t bit=0,localID=0,face=0,line=0; };
 std::array<GapSite,9> gapSites{};
 std::array<RP977Demand,RP977_DEMAND_MAX_ROWS> demands{};
 uint32_t demandCount=0,demandAttempted=0,demandFlags=RP977_DEMAND_COMPLETE;
 uint32_t gaps=0,objects=0,excludedDynamic=0;
};
// Caller/render preparation phase only, before native worker handoff. Reuses
// production material/face helpers, not A1 or main-view retained membership.
// Ordinary missing-resource omissions are covered; capture-only failures remain unavailable.

uint64_t residentGeometryRevision();
bool animatedCaptureEnabled();
void animationCaptureKey(const float center[3],float farClip,uint64_t& life,uint64_t& phase);

// Retain only an actual successfully started local capture, never prepared-only churn.
void retainResidentCoverage(const DrawFaces&,uint64_t ticketSerial);
bool prepareDrawFaces(const DBFrameParams& base,const float center[3],float farClip,DrawFaces& output,uint64_t ticketSerial=0, uint64_t geometryRevision=0);
}
