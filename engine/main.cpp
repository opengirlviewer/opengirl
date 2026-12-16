#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <cstdio>
#include <cstring>
#include <cmath>
#include <string>
#include <vector>

#include "renderer_api.h"
#include "renderer_types.h"
#include "math_types.h"
#include "gltf_loader.h"
#include "terrain_system.h"
#include "imgui_login.h"
#include "../shim/shim_context.h"
#include <imgui.h>

// Shared ImGui input + OS cursor handler (also used by the Haskell viewer).
extern "C" uint8_t OverlaySystem_ForwardWndProc(void* hwnd, uint32_t msg, uintptr_t wParam, intptr_t lParam);

// Input state (local to main.cpp, no longer shared with engine)
struct InputState {
    bool forward  = false;
    bool back     = false;
    bool left     = false;
    bool right    = false;
    bool up       = false;
    bool down     = false;
    bool lookLeft  = false;
    bool lookRight = false;
    bool lookUp    = false;
    bool lookDown  = false;
    float mouseDeltaX = 0.0f;
    float mouseDeltaY = 0.0f;
    float scrollDelta = 0.0f;
    bool  rightMouseDown = false;
    bool  middleMouseDown = false;
};

// ======================================================================
// Scene state (owned by main.cpp in M6)
// ======================================================================

static bool gRunning = true;
static InputState gInput = {};
static int gLastMouseX = 0;
static int gLastMouseY = 0;
static bool gMouseTracking = false;

// Camera state (P5c: elevated starting position for terrain overview)
static float gCameraPos[3]  = {0.0f, 40.0f, 60.0f};
static float gCameraYaw     = -90.0f;  // degrees, facing -Z
static float gCameraPitch   = -15.0f;  // degrees, looking down at terrain

// Resource handles
static BufferHandle gSphereVB = INVALID_BUFFER;
static BufferHandle gSphereIB = INVALID_BUFFER;
static BufferHandle gGroundVB = INVALID_BUFFER;
static BufferHandle gGroundIB = INVALID_BUFFER;
static uint32_t gSphereIndexCount = 0;
static uint32_t gGroundIndexCount = 0;

static constexpr int NUM_SPHERE_MATERIALS = 5;
static constexpr int NUM_SPHERES = 10;  // P4: More spheres to demonstrate instancing
static MaterialHandle gSphereMaterials[NUM_SPHERE_MATERIALS] = {};
static MaterialHandle gGroundMaterial = INVALID_MATERIAL;

// M7c: Transparent spheres
static constexpr int NUM_TRANSPARENT = 2;
static MaterialHandle gTransparentMaterials[NUM_TRANSPARENT] = {};

// Texture handles (M7a)
static TextureHandle gGroundAlbedoTex = INVALID_TEXTURE;
static TextureHandle gSphereAlbedoTextures[NUM_SPHERE_MATERIALS] = {};

// M7d: glTF model
static LoadedModel gLoadedModel;
static bool gModelLoaded = false;

// P5b: Skinned mesh demo
static BufferHandle gArmVB = INVALID_BUFFER;
static BufferHandle gArmIB = INVALID_BUFFER;
static uint32_t gArmIndexCount = 0;
static MaterialHandle gArmMaterial = INVALID_MATERIAL;

// P5c: Terrain
static TerrainSystem gTerrain;
static TextureHandle gTerrainLayerTextures[4] = {};
static bool gTerrainLoaded = false;

// P7d: Water
static BufferHandle gWaterVB = INVALID_BUFFER;
static BufferHandle gWaterIB = INVALID_BUFFER;
static uint32_t gWaterIndexCount = 0;

// P8a-3: Stress test scene
static bool gStressMode = false;
static constexpr int STRESS_SPHERE_COUNT = 500;
static constexpr int STRESS_MATERIAL_COUNT = 50;
static constexpr int STRESS_SKINNED_COUNT = 10;
static MaterialHandle gStressMaterials[STRESS_MATERIAL_COUNT] = {};
static bool gStressMaterialsCreated = false;

// ======================================================================
// Camera update (moved from VulkanEngine::update)
// ======================================================================

static void updateCamera(float deltaTime, const InputState& input) {
    constexpr float LOOK_SPEED = 90.0f;
    if (input.lookLeft)  gCameraYaw   -= LOOK_SPEED * deltaTime;
    if (input.lookRight) gCameraYaw   += LOOK_SPEED * deltaTime;
    if (input.lookUp)    gCameraPitch += LOOK_SPEED * deltaTime;
    if (input.lookDown)  gCameraPitch -= LOOK_SPEED * deltaTime;

    constexpr float MOUSE_SENSITIVITY = 0.15f;
    if (input.rightMouseDown) {
        gCameraYaw   += input.mouseDeltaX * MOUSE_SENSITIVITY;
        gCameraPitch -= input.mouseDeltaY * MOUSE_SENSITIVITY;
    }

    if (gCameraPitch >  89.0f) gCameraPitch =  89.0f;
    if (gCameraPitch < -89.0f) gCameraPitch = -89.0f;

    float yawRad = radians(gCameraYaw);
    float pitchRad = radians(gCameraPitch);
    Vec3 forward = {
        cosf(pitchRad) * cosf(yawRad),
        sinf(pitchRad),
        cosf(pitchRad) * sinf(yawRad)
    };
    forward = normalize(forward);

    Vec3 worldUp = {0.0f, 1.0f, 0.0f};
    Vec3 right = normalize(cross(forward, worldUp));
    Vec3 up = normalize(cross(right, forward));

    constexpr float MOVE_SPEED = 20.0f;
    constexpr float SCROLL_SPEED = 5.0f;
    Vec3 pos = {gCameraPos[0], gCameraPos[1], gCameraPos[2]};

    if (input.forward) pos += forward * (MOVE_SPEED * deltaTime);
    if (input.back)    pos += forward * (-MOVE_SPEED * deltaTime);
    if (input.right)   pos += right * (MOVE_SPEED * deltaTime);
    if (input.left)    pos += right * (-MOVE_SPEED * deltaTime);
    if (input.up)      pos += worldUp * (MOVE_SPEED * deltaTime);
    if (input.down)    pos += worldUp * (-MOVE_SPEED * deltaTime);

    constexpr float PAN_SPEED = 0.01f;
    if (input.middleMouseDown) {
        pos += right * (-input.mouseDeltaX * PAN_SPEED);
        pos += up * (input.mouseDeltaY * PAN_SPEED);
    }

    if (input.scrollDelta != 0.0f) {
        pos += forward * (input.scrollDelta * SCROLL_SPEED);
    }

    gCameraPos[0] = pos.x;
    gCameraPos[1] = pos.y;
    gCameraPos[2] = pos.z;
}

static CameraParams computeCamera(uint32_t width, uint32_t height) {
    float aspect = static_cast<float>(width) / static_cast<float>(height);

    Vec3 eye = {gCameraPos[0], gCameraPos[1], gCameraPos[2]};
    float yawRad = radians(gCameraYaw);
    float pitchRad = radians(gCameraPitch);
    Vec3 forward = {
        cosf(pitchRad) * cosf(yawRad),
        sinf(pitchRad),
        cosf(pitchRad) * sinf(yawRad)
    };
    Vec3 center = eye + forward;
    Vec3 up = {0.0f, 1.0f, 0.0f};

    Mat4 view = mat4LookAt(eye, center, up);
    Mat4 proj = mat4Perspective(radians(60.0f), aspect, 0.1f, 500.0f);

    CameraParams cam;
    memcpy(cam.viewMatrix, view.m, sizeof(float) * 16);
    memcpy(cam.projMatrix, proj.m, sizeof(float) * 16);
    cam.position[0] = eye.x;
    cam.position[1] = eye.y;
    cam.position[2] = eye.z;
    return cam;
}

// ======================================================================
// Procedural texture generation (M7a)
// ======================================================================

static TextureHandle createCheckerboardTexture(uint32_t size, uint32_t tileSize,
                                                const uint8_t colorA[3], const uint8_t colorB[3]) {
    std::vector<uint8_t> pixels(size * size * 4);
    for (uint32_t y = 0; y < size; y++) {
        for (uint32_t x = 0; x < size; x++) {
            bool isA = ((x / tileSize) + (y / tileSize)) % 2 == 0;
            uint32_t idx = (y * size + x) * 4;
            pixels[idx + 0] = isA ? colorA[0] : colorB[0];
            pixels[idx + 1] = isA ? colorA[1] : colorB[1];
            pixels[idx + 2] = isA ? colorA[2] : colorB[2];
            pixels[idx + 3] = 255;
        }
    }
    return Renderer_CreateTexture(size, size, pixels.data());
}

static TextureHandle createSolidTexture(uint32_t size, const uint8_t color[3]) {
    std::vector<uint8_t> pixels(size * size * 4);
    for (uint32_t i = 0; i < size * size; i++) {
        pixels[i * 4 + 0] = color[0];
        pixels[i * 4 + 1] = color[1];
        pixels[i * 4 + 2] = color[2];
        pixels[i * 4 + 3] = 255;
    }
    return Renderer_CreateTexture(size, size, pixels.data());
}

// ======================================================================
// P5b: Procedural skinned arm (two-bone demo)
// ======================================================================

static void generateSkinnedArm(std::vector<SkinnedPBRVertex>& outVerts,
                                std::vector<uint16_t>& outIndices) {
    constexpr int SEGMENTS = 12;
    constexpr int ROWS = 10;
    constexpr float RADIUS = 0.15f;
    constexpr float HEIGHT = 3.0f;
    constexpr float JOINT_Y = 1.5f;    // bone 1 joint position
    constexpr float BLEND_HALF = 0.5f;  // blend zone half-width around joint

    outVerts.clear();
    outIndices.clear();

    // Generate cylinder vertices
    for (int row = 0; row <= ROWS; row++) {
        float t = static_cast<float>(row) / static_cast<float>(ROWS);
        float y = t * HEIGHT;

        for (int seg = 0; seg <= SEGMENTS; seg++) {
            float angle = static_cast<float>(seg) / static_cast<float>(SEGMENTS) * 6.2831853f;
            float cx = cosf(angle);
            float cz = sinf(angle);

            SkinnedPBRVertex v = {};
            v.pos[0] = cx * RADIUS;
            v.pos[1] = y;
            v.pos[2] = cz * RADIUS;
            v.normal[0] = cx;
            v.normal[1] = 0.0f;
            v.normal[2] = cz;
            v.texCoord[0] = static_cast<float>(seg) / static_cast<float>(SEGMENTS);
            v.texCoord[1] = t;
            v.tangent[0] = -cz;
            v.tangent[1] = 0.0f;
            v.tangent[2] = cx;
            v.tangent[3] = 1.0f;

            // Skinning weights: blend between bone 0 and bone 1 around JOINT_Y
            float dist = y - JOINT_Y;
            float blend = 0.0f;
            if (dist >= BLEND_HALF) {
                blend = 1.0f;  // fully bone 1
            } else if (dist > -BLEND_HALF) {
                blend = (dist + BLEND_HALF) / (2.0f * BLEND_HALF);
            }
            // else blend = 0.0f (fully bone 0)

            v.jointIndices[0] = 0;
            v.jointIndices[1] = 1;
            v.jointIndices[2] = 0;
            v.jointIndices[3] = 0;
            v.jointWeights[0] = 1.0f - blend;
            v.jointWeights[1] = blend;
            v.jointWeights[2] = 0.0f;
            v.jointWeights[3] = 0.0f;

            outVerts.push_back(v);
        }
    }

    // Generate indices (quads as 2 triangles, CW winding)
    uint32_t vertsPerRow = SEGMENTS + 1;
    for (int row = 0; row < ROWS; row++) {
        for (int seg = 0; seg < SEGMENTS; seg++) {
            uint16_t tl = static_cast<uint16_t>(row * vertsPerRow + seg);
            uint16_t tr = static_cast<uint16_t>(row * vertsPerRow + seg + 1);
            uint16_t bl = static_cast<uint16_t>((row + 1) * vertsPerRow + seg);
            uint16_t br = static_cast<uint16_t>((row + 1) * vertsPerRow + seg + 1);

            outIndices.push_back(tl);
            outIndices.push_back(bl);
            outIndices.push_back(tr);
            outIndices.push_back(tr);
            outIndices.push_back(bl);
            outIndices.push_back(br);
        }
    }
}

// ======================================================================
// P8a-3: Stress scene material creation
// ======================================================================

static void createStressMaterials() {
    if (gStressMaterialsCreated) return;
    for (int i = 0; i < STRESS_MATERIAL_COUNT; i++) {
        MaterialParams mp;
        float t = static_cast<float>(i) / static_cast<float>(STRESS_MATERIAL_COUNT);
        // HSV-like color spread
        float h = t * 6.0f;
        int hi = static_cast<int>(h) % 6;
        float f = h - static_cast<float>(static_cast<int>(h));
        switch (hi) {
        case 0: mp.baseColor[0]=1.0f; mp.baseColor[1]=f;    mp.baseColor[2]=0.0f; break;
        case 1: mp.baseColor[0]=1.0f-f; mp.baseColor[1]=1.0f; mp.baseColor[2]=0.0f; break;
        case 2: mp.baseColor[0]=0.0f; mp.baseColor[1]=1.0f; mp.baseColor[2]=f;    break;
        case 3: mp.baseColor[0]=0.0f; mp.baseColor[1]=1.0f-f; mp.baseColor[2]=1.0f; break;
        case 4: mp.baseColor[0]=f;    mp.baseColor[1]=0.0f; mp.baseColor[2]=1.0f; break;
        default: mp.baseColor[0]=1.0f; mp.baseColor[1]=0.0f; mp.baseColor[2]=1.0f-f; break;
        }
        mp.baseColor[3] = 1.0f;
        mp.metallic = (i % 3 == 0) ? 1.0f : 0.0f;
        mp.roughness = 0.1f + 0.8f * t;
        gStressMaterials[i] = Renderer_CreateMaterial(mp);
    }
    gStressMaterialsCreated = true;
    fprintf(stdout, "P8a-3: Created %d stress materials\n", STRESS_MATERIAL_COUNT);
}

static void destroyStressMaterials() {
    if (!gStressMaterialsCreated) return;
    for (int i = 0; i < STRESS_MATERIAL_COUNT; i++) {
        Renderer_DestroyMaterial(gStressMaterials[i]);
        gStressMaterials[i] = INVALID_MATERIAL;
    }
    gStressMaterialsCreated = false;
}

// ======================================================================
// Scene creation
// ======================================================================

static void createScene() {
    // Sphere geometry
    std::vector<PBRVertex> sphereVerts;
    std::vector<uint16_t> sphereIndices;
    generateSphere(1.0f, 32, 64, sphereVerts, sphereIndices);
    gSphereIndexCount = static_cast<uint32_t>(sphereIndices.size());

    gSphereVB = Renderer_CreateBuffer(BufferType::Vertex,
        static_cast<uint32_t>(sphereVerts.size() * sizeof(PBRVertex)),
        sphereVerts.data());
    gSphereIB = Renderer_CreateBuffer(BufferType::Index,
        static_cast<uint32_t>(sphereIndices.size() * sizeof(uint16_t)),
        sphereIndices.data());

    // Ground geometry
    std::vector<PBRVertex> groundVerts;
    std::vector<uint16_t> groundIndices;
    generateGroundPlane(10.0f, -1.0f, groundVerts, groundIndices);
    gGroundIndexCount = static_cast<uint32_t>(groundIndices.size());

    gGroundVB = Renderer_CreateBuffer(BufferType::Vertex,
        static_cast<uint32_t>(groundVerts.size() * sizeof(PBRVertex)),
        groundVerts.data());
    gGroundIB = Renderer_CreateBuffer(BufferType::Index,
        static_cast<uint32_t>(groundIndices.size() * sizeof(uint16_t)),
        groundIndices.data());

    // Create procedural textures (M7a)
    const uint8_t checkerA[] = {180, 180, 180};
    const uint8_t checkerB[] = {80, 80, 80};
    gGroundAlbedoTex = createCheckerboardTexture(256, 32, checkerA, checkerB);

    struct SphereTexDef { uint8_t r, g, b; };
    SphereTexDef sphereColors[] = {
        {230, 50, 50},    // Red
        {50, 100, 230},   // Blue
        {255, 220, 145},  // Gold
        {247, 245, 242},  // Chrome
        {75, 205, 75},    // Green
    };
    for (int i = 0; i < NUM_SPHERE_MATERIALS; i++) {
        const uint8_t c[] = {sphereColors[i].r, sphereColors[i].g, sphereColors[i].b};
        gSphereAlbedoTextures[i] = createSolidTexture(64, c);
    }
    fprintf(stdout, "Procedural textures created.\n");

    // Materials (5 PBR demo + 1 ground)
    struct MatDef {
        float metallic;
        float roughness;
        const char* name;
    };
    MatDef defs[] = {
        {0.0f, 0.7f, "Rough Plastic (Red)"},
        {0.0f, 0.1f, "Smooth Plastic (Blue)"},
        {1.0f, 0.3f, "Polished Gold"},
        {1.0f, 0.05f, "Chrome"},
        {0.5f, 0.5f, "Semi-metallic (Green)"},
    };

    for (int i = 0; i < NUM_SPHERE_MATERIALS; i++) {
        MaterialParams mp;
        mp.baseColor[0] = 1.0f;
        mp.baseColor[1] = 1.0f;
        mp.baseColor[2] = 1.0f;
        mp.baseColor[3] = 1.0f;
        mp.metallic = defs[i].metallic;
        mp.roughness = defs[i].roughness;
        mp.albedoTexture = gSphereAlbedoTextures[i];
        gSphereMaterials[i] = Renderer_CreateMaterial(mp);
        fprintf(stdout, "Material %d: %s (textured)\n", i, defs[i].name);
    }

    MaterialParams groundMp;
    groundMp.baseColor[0] = 1.0f;
    groundMp.baseColor[1] = 1.0f;
    groundMp.baseColor[2] = 1.0f;
    groundMp.baseColor[3] = 1.0f;
    groundMp.metallic = 0.0f;
    groundMp.roughness = 0.8f;
    groundMp.albedoTexture = gGroundAlbedoTex;
    gGroundMaterial = Renderer_CreateMaterial(groundMp);
    fprintf(stdout, "Material 5: Ground (Checkerboard)\n");

    // M7c: Transparent materials
    {
        MaterialParams tp;
        tp.baseColor[0] = 0.8f; tp.baseColor[1] = 0.2f; tp.baseColor[2] = 0.2f;
        tp.baseColor[3] = 0.4f;  // 40% alpha
        tp.metallic = 0.0f;
        tp.roughness = 0.3f;
        gTransparentMaterials[0] = Renderer_CreateMaterial(tp);
        fprintf(stdout, "Material 6: Transparent Red (alpha=0.4)\n");
    }
    {
        MaterialParams tp;
        tp.baseColor[0] = 0.2f; tp.baseColor[1] = 0.5f; tp.baseColor[2] = 0.9f;
        tp.baseColor[3] = 0.5f;  // 50% alpha
        tp.metallic = 0.0f;
        tp.roughness = 0.15f;
        gTransparentMaterials[1] = Renderer_CreateMaterial(tp);
        fprintf(stdout, "Material 7: Transparent Blue (alpha=0.5)\n");
    }

    // P5b: Skinned arm mesh
    {
        std::vector<SkinnedPBRVertex> armVerts;
        std::vector<uint16_t> armIndices;
        generateSkinnedArm(armVerts, armIndices);
        gArmIndexCount = static_cast<uint32_t>(armIndices.size());

        gArmVB = Renderer_CreateSkinnedBuffer(   // VQUANT: rigged data -> skinned upload
            static_cast<uint32_t>(armVerts.size()), armVerts.data());
        gArmIB = Renderer_CreateBuffer(BufferType::Index,
            static_cast<uint32_t>(armIndices.size() * sizeof(uint16_t)),
            armIndices.data());

        MaterialParams armMp;
        armMp.baseColor[0] = 0.9f;
        armMp.baseColor[1] = 0.7f;
        armMp.baseColor[2] = 0.5f;
        armMp.baseColor[3] = 1.0f;
        armMp.metallic = 0.0f;
        armMp.roughness = 0.6f;
        gArmMaterial = Renderer_CreateMaterial(armMp);
        fprintf(stdout, "P5b: Skinned arm created: %u verts, %u indices\n",
                static_cast<uint32_t>(armVerts.size()), gArmIndexCount);
    }

    // P5c: Terrain setup (cite: INT-ENV-001)
    {
        // Generate 257x257 heightmap: multi-octave sine waves (rolling hills)
        constexpr uint32_t GRID = TERRAIN_GRIDS_PER_EDGE;
        std::vector<float> heightmap(GRID * GRID);
        for (uint32_t z = 0; z < GRID; z++) {
            for (uint32_t x = 0; x < GRID; x++) {
                float fx = static_cast<float>(x) / static_cast<float>(GRID - 1);
                float fz = static_cast<float>(z) / static_cast<float>(GRID - 1);
                float h = 0.0f;
                // Octave 1: large rolling hills
                h += sinf(fx * 3.0f * 3.14159f) * cosf(fz * 2.5f * 3.14159f) * 8.0f;
                // Octave 2: medium bumps
                h += sinf(fx * 7.0f * 3.14159f + 1.2f) * cosf(fz * 6.0f * 3.14159f + 0.8f) * 3.0f;
                // Octave 3: small details
                h += sinf(fx * 15.0f * 3.14159f + 2.5f) * cosf(fz * 13.0f * 3.14159f + 1.5f) * 1.0f;
                // Base offset so terrain ranges ~-2 to ~22
                h += 10.0f;
                heightmap[z * GRID + x] = h;
            }
        }

        // Create 4 terrain layer textures (solid colors for demo)
        const uint8_t sandColor[]  = {210, 180, 120};  // tan/sand (lowest)
        const uint8_t grassColor[] = { 60, 140,  40};  // green/grass
        const uint8_t rockColor[]  = {130, 120, 110};  // gray/rock
        const uint8_t snowColor[]  = {240, 240, 250};  // white/snow (highest)

        gTerrainLayerTextures[0] = createSolidTexture(64, sandColor);
        gTerrainLayerTextures[1] = createSolidTexture(64, grassColor);
        gTerrainLayerTextures[2] = createSolidTexture(64, rockColor);
        gTerrainLayerTextures[3] = createSolidTexture(64, snowColor);

        // Load terrain through renderer API
        Renderer_LoadTerrainHeightmap(heightmap.data(), GRID);
        Renderer_SetTerrainParams(-2.0f, 24.0f, 1.0f / 16.0f);
        Renderer_SetTerrainTextures(gTerrainLayerTextures[0], gTerrainLayerTextures[1],
                                     gTerrainLayerTextures[2], gTerrainLayerTextures[3]);

        gTerrainLoaded = true;
        fprintf(stdout, "P5c: Terrain loaded: %ux%u heightmap, 4 layer textures\n", GRID, GRID);
    }

    // P7d: Water plane (cite: INT-ENV-001)
    {
        float waterY = 8.0f;  // Water level at height 8
        float halfSize = 128.0f;  // Cover full terrain region

        std::vector<PBRVertex> waterVerts;
        std::vector<uint16_t> waterIndices;
        generateGroundPlane(halfSize, waterY, waterVerts, waterIndices);
        gWaterIndexCount = static_cast<uint32_t>(waterIndices.size());

        gWaterVB = Renderer_CreateBuffer(BufferType::Vertex,
            static_cast<uint32_t>(waterVerts.size() * sizeof(PBRVertex)),
            waterVerts.data());
        gWaterIB = Renderer_CreateBuffer(BufferType::Index,
            static_cast<uint32_t>(waterIndices.size() * sizeof(uint16_t)),
            waterIndices.data());

        fprintf(stdout, "P7d: Water plane created at y=%.1f\n", waterY);
    }

    fprintf(stdout, "Scene created: %u sphere indices, %u ground indices\n",
            gSphereIndexCount, gGroundIndexCount);
}

static void destroyScene() {
    // P7d: Water
    Renderer_DestroyBuffer(gWaterVB);
    Renderer_DestroyBuffer(gWaterIB);

    // P5c: Terrain textures (terrain system cleanup is handled by engine)
    for (int i = 0; i < 4; i++) {
        Renderer_DestroyTexture(gTerrainLayerTextures[i]);
    }

    // P5b: Skinned arm
    Renderer_DestroyMaterial(gArmMaterial);
    Renderer_DestroyBuffer(gArmVB);
    Renderer_DestroyBuffer(gArmIB);

    for (int i = 0; i < NUM_TRANSPARENT; i++) {
        Renderer_DestroyMaterial(gTransparentMaterials[i]);
    }
    for (int i = 0; i < NUM_SPHERE_MATERIALS; i++) {
        Renderer_DestroyMaterial(gSphereMaterials[i]);
    }
    Renderer_DestroyMaterial(gGroundMaterial);

    for (int i = 0; i < NUM_SPHERE_MATERIALS; i++) {
        Renderer_DestroyTexture(gSphereAlbedoTextures[i]);
    }
    Renderer_DestroyTexture(gGroundAlbedoTex);

    Renderer_DestroyBuffer(gSphereVB);
    Renderer_DestroyBuffer(gSphereIB);
    Renderer_DestroyBuffer(gGroundVB);
    Renderer_DestroyBuffer(gGroundIB);
}

// ======================================================================
// Window procedure
// ======================================================================

static LRESULT CALLBACK WindowProc(HWND hwnd, UINT msg, WPARAM wParam, LPARAM lParam) {
    // M8: Let ImGui process input first
    if (OverlaySystem_ForwardWndProc(hwnd, msg, wParam, lParam))
        return true;

    auto setKey = [](WPARAM key, bool pressed) {
        switch (key) {
        case 'W':          gInput.forward   = pressed; break;
        case 'S':          gInput.back      = pressed; break;
        case 'A':          gInput.left      = pressed; break;
        case 'D':          gInput.right     = pressed; break;
        case VK_SPACE:     gInput.up        = pressed; break;
        case VK_SHIFT:     gInput.down      = pressed; break;
        case VK_LEFT:      gInput.lookLeft  = pressed; break;
        case VK_RIGHT:     gInput.lookRight = pressed; break;
        case VK_UP:        gInput.lookUp    = pressed; break;
        case VK_DOWN:      gInput.lookDown  = pressed; break;
        }
    };

    switch (msg) {
    case WM_CLOSE:
    case WM_DESTROY:
        gRunning = false;
        PostQuitMessage(0);
        return 0;

    case WM_SIZE: {
        uint32_t w = LOWORD(lParam);
        uint32_t h = HIWORD(lParam);
        if (w > 0 && h > 0) {
            Renderer_NotifyResize(w, h);
        }
        return 0;
    }

    case WM_KEYDOWN:
        if (wParam == VK_ESCAPE) {
            gRunning = false;
            PostQuitMessage(0);
            return 0;
        }
        if (wParam == VK_F1) {
            Renderer_ToggleImGui();
            return 0;
        }
        if (wParam == VK_F2) {
            gStressMode = !gStressMode;
            if (gStressMode) createStressMaterials();
            fprintf(stdout, "P8a-3: Stress mode %s\n", gStressMode ? "ON" : "OFF");
            return 0;
        }
        setKey(wParam, true);
        return 0;

    case WM_KEYUP:
        setKey(wParam, false);
        return 0;

    case WM_RBUTTONDOWN:
        if (ImGui::GetIO().WantCaptureMouse) return 0;
        gInput.rightMouseDown = true;
        gLastMouseX = (int)(short)LOWORD(lParam);
        gLastMouseY = (int)(short)HIWORD(lParam);
        gMouseTracking = true;
        SetCapture(hwnd);
        return 0;

    case WM_RBUTTONUP:
        gInput.rightMouseDown = false;
        gMouseTracking = false;
        ReleaseCapture();
        return 0;

    case WM_MBUTTONDOWN:
        if (ImGui::GetIO().WantCaptureMouse) return 0;
        gInput.middleMouseDown = true;
        gLastMouseX = (int)(short)LOWORD(lParam);
        gLastMouseY = (int)(short)HIWORD(lParam);
        gMouseTracking = true;
        SetCapture(hwnd);
        return 0;

    case WM_MBUTTONUP:
        gInput.middleMouseDown = false;
        gMouseTracking = false;
        ReleaseCapture();
        return 0;

    case WM_MOUSEMOVE:
        if (gMouseTracking) {
            int mx = (int)(short)LOWORD(lParam);
            int my = (int)(short)HIWORD(lParam);
            gInput.mouseDeltaX += static_cast<float>(mx - gLastMouseX);
            gInput.mouseDeltaY += static_cast<float>(my - gLastMouseY);
            gLastMouseX = mx;
            gLastMouseY = my;
        }
        return 0;

    case WM_MOUSEWHEEL: {
        if (ImGui::GetIO().WantCaptureMouse) return 0;
        short zDelta = GET_WHEEL_DELTA_WPARAM(wParam);
        gInput.scrollDelta += static_cast<float>(zDelta) / 120.0f;
        return 0;
    }
    }

    return DefWindowProcW(hwnd, msg, wParam, lParam);
}

// ======================================================================
// Entry point
// ======================================================================

int WINAPI WinMain(HINSTANCE hInstance, HINSTANCE, LPSTR, int) {
    AllocConsole();
    FILE* fp;
    freopen_s(&fp, "CONOUT$", "w", stdout);
    freopen_s(&fp, "CONOUT$", "w", stderr);

    const wchar_t CLASS_NAME[] = L"SLEngineWindowClass";
    constexpr uint32_t WINDOW_WIDTH = 1280;
    constexpr uint32_t WINDOW_HEIGHT = 720;

    WNDCLASSEXW wc = {};
    wc.cbSize = sizeof(WNDCLASSEXW);
    wc.style = CS_HREDRAW | CS_VREDRAW;
    wc.lpfnWndProc = WindowProc;
    wc.hInstance = hInstance;
    wc.hCursor = LoadCursor(nullptr, IDC_ARROW);
    wc.lpszClassName = CLASS_NAME;
    RegisterClassExW(&wc);

    RECT rect = {0, 0, static_cast<LONG>(WINDOW_WIDTH), static_cast<LONG>(WINDOW_HEIGHT)};
    AdjustWindowRect(&rect, WS_OVERLAPPEDWINDOW, FALSE);

    HWND hwnd = CreateWindowExW(
        0, CLASS_NAME,
        L"SL Engine \u2014 P8: Hardening",
        WS_OVERLAPPEDWINDOW,
        CW_USEDEFAULT, CW_USEDEFAULT,
        rect.right - rect.left, rect.bottom - rect.top,
        nullptr, nullptr, hInstance, nullptr);

    if (!hwnd) {
        fprintf(stderr, "Failed to create window.\n");
        return 1;
    }

    ShowWindow(hwnd, SW_SHOW);
    UpdateWindow(hwnd);

    // Initialize renderer via API
    RendererConfig config;
    config.windowHandle = hwnd;
    config.width = WINDOW_WIDTH;
    config.height = WINDOW_HEIGHT;
    Renderer_Init(config);

    // P10D: Initialize shim (starts diagnostic socket if SL_DIAG enabled)
    Shim_Init();

    // P14: Initialize ImGui login panel
    ImGuiLogin_Init();

    // Create scene resources via API
    createScene();

    // M7d: Try to load a glTF model from exe directory
    {
        char exePath[MAX_PATH];
        GetModuleFileNameA(nullptr, exePath, MAX_PATH);
        std::string exeDir(exePath);
        auto pos = exeDir.find_last_of("\\/");
        if (pos != std::string::npos) exeDir = exeDir.substr(0, pos);
        std::string modelPath = exeDir + "\\model.glb";

        if (loadGLTF(modelPath.c_str(), gLoadedModel)) {
            gModelLoaded = true;
            fprintf(stdout, "[M7d] Loaded glTF model: %zu meshes\n", gLoadedModel.meshes.size());
        } else {
            fprintf(stdout, "[M7d] No model.glb found in exe directory, using procedural scene only\n");
        }
    }

    fprintf(stdout, "\nControls:\n");
    fprintf(stdout, "  WASD          - Move\n");
    fprintf(stdout, "  Space/Shift   - Up/Down\n");
    fprintf(stdout, "  Arrow keys    - Look\n");
    fprintf(stdout, "  Right-drag    - Mouse look\n");
    fprintf(stdout, "  Middle-drag   - Pan\n");
    fprintf(stdout, "  Scroll wheel  - Zoom\n");
    fprintf(stdout, "  F1            - Toggle debug overlay\n");
    fprintf(stdout, "  F2            - Toggle stress scene (500+ draws)\n");
    fprintf(stdout, "  Escape        - Quit\n\n");

    // Timing
    LARGE_INTEGER freq, lastTime, now;
    QueryPerformanceFrequency(&freq);
    QueryPerformanceCounter(&lastTime);

    MSG msg = {};
    while (gRunning) {
        while (PeekMessageW(&msg, nullptr, 0, 0, PM_REMOVE)) {
            TranslateMessage(&msg);
            DispatchMessageW(&msg);
            if (msg.message == WM_QUIT) gRunning = false;
        }

        if (gRunning) {
            QueryPerformanceCounter(&now);
            float dt = static_cast<float>(now.QuadPart - lastTime.QuadPart) /
                       static_cast<float>(freq.QuadPart);
            lastTime = now;
            if (dt > 0.1f) dt = 0.1f;

            updateCamera(dt, gInput);
            gInput.mouseDeltaX = 0.0f;
            gInput.mouseDeltaY = 0.0f;
            gInput.scrollDelta = 0.0f;

            // Get window size for aspect ratio
            RECT clientRect;
            GetClientRect(hwnd, &clientRect);
            uint32_t winW = static_cast<uint32_t>(clientRect.right - clientRect.left);
            uint32_t winH = static_cast<uint32_t>(clientRect.bottom - clientRect.top);
            if (winW == 0) winW = WINDOW_WIDTH;
            if (winH == 0) winH = WINDOW_HEIGHT;

            CameraParams cam = computeCamera(winW, winH);

            static float iblIntensity = 0.3f;

            EnvironmentParams env;
            env.sunDirection[0] = 0.5f;
            env.sunDirection[1] = 1.0f;
            env.sunDirection[2] = 0.3f;
            env.sunColor[0] = 3.0f;
            env.sunColor[1] = 2.8f;
            env.sunColor[2] = 2.5f;
            env.ambientIntensity = iblIntensity;

            // P3: Point light definitions (static for ImGui persistence)
            static struct PointLightDef {
                float pos[3];
                float color[3];
                float intensity;
                float radius;
            } pointLights[4] = {
                {{-3.0f, 2.0f, 2.0f}, {1.0f, 0.3f, 0.3f}, 5.0f, 8.0f},  // Red
                {{ 3.0f, 2.0f, 2.0f}, {0.3f, 0.3f, 1.0f}, 5.0f, 8.0f},  // Blue
                {{ 0.0f, 3.0f,-2.0f}, {0.3f, 1.0f, 0.3f}, 5.0f, 8.0f},  // Green
                {{ 0.0f, 1.5f, 4.0f}, {1.0f, 0.9f, 0.6f}, 4.0f, 10.0f}, // Warm
            };

            Shim_BeginFrame();  // calls Renderer_BeginFrame() + diag hooks
            Renderer_SetCamera(cam);
            Renderer_SetEnvironment(env);

            // P7a: EEP sky parameters (cite: INT-ENV-001)
            {
                SkyParams sky;
                sky.sunDirection[0] = env.sunDirection[0];
                sky.sunDirection[1] = env.sunDirection[1];
                sky.sunDirection[2] = env.sunDirection[2];
                sky.moonDirection[0] = -0.5f;
                sky.moonDirection[1] = -0.3f;
                sky.moonDirection[2] = 0.2f;
                sky.sunlightColor[0] = 3.0f; sky.sunlightColor[1] = 2.8f; sky.sunlightColor[2] = 2.5f;
                sky.ambientColor[0] = 0.15f; sky.ambientColor[1] = 0.18f; sky.ambientColor[2] = 0.25f;
                sky.blueDensity[0] = 0.22f; sky.blueDensity[1] = 0.38f; sky.blueDensity[2] = 0.72f;
                sky.blueHorizon[0] = 0.5f; sky.blueHorizon[1] = 0.6f; sky.blueHorizon[2] = 0.78f;
                sky.hazeDensity = 0.7f;
                sky.hazeHorizon = 0.19f;
                sky.sunScale = 1.0f;
                sky.gamma = 1.0f;
                sky.glow[0] = 5.0f; sky.glow[1] = 0.001f; sky.glow[2] = -0.48f;
                sky.maxY = 1.6f;
                sky.densityMultiplier = 1.0f;
                sky.distanceMultiplier = 1.0f;
                sky.moonBrightness = 0.5f;
                sky.starBrightness = 0.0f;
                Renderer_SetSkyParams(sky);
            }

            // P7d: Water parameters (cite: INT-ENV-001)
            {
                static float waterPhase = 0.0f;
                waterPhase += dt;
                WaterParams water;
                water.waterHeight = 8.0f;
                water.fogColor[0] = 0.15f; water.fogColor[1] = 0.28f; water.fogColor[2] = 0.35f;
                water.fogDensity = 0.1f;
                water.waveDir1[0] = 1.0f; water.waveDir1[1] = 0.0f;
                water.waveDir2[0] = 0.7f; water.waveDir2[1] = 0.7f;
                water.normalScale = 2.0f;
                water.fresnelScale = 1.0f;
                water.fresnelOffset = 0.04f;
                water.phaseTime = waterPhase;
                water.blurMultiplier = 1.0f;
                Renderer_SetWaterParams(water);
            }

            // P3: Build light array (sun directional + point lights)
            {
                LightData lights[5];
                // Sun directional (matches env)
                lights[0].type = LightType::Directional;
                lights[0].direction[0] = env.sunDirection[0];
                lights[0].direction[1] = env.sunDirection[1];
                lights[0].direction[2] = env.sunDirection[2];
                lights[0].color[0] = env.sunColor[0];
                lights[0].color[1] = env.sunColor[1];
                lights[0].color[2] = env.sunColor[2];
                lights[0].intensity = 1.0f;

                for (int i = 0; i < 4; i++) {
                    lights[i + 1].type = LightType::Point;
                    lights[i + 1].position[0] = pointLights[i].pos[0];
                    lights[i + 1].position[1] = pointLights[i].pos[1];
                    lights[i + 1].position[2] = pointLights[i].pos[2];
                    lights[i + 1].color[0] = pointLights[i].color[0];
                    lights[i + 1].color[1] = pointLights[i].color[1];
                    lights[i + 1].color[2] = pointLights[i].color[2];
                    lights[i + 1].intensity = pointLights[i].intensity;
                    lights[i + 1].radius = pointLights[i].radius;
                }
                Renderer_SetLights(lights, 5);
            }

            // M8: Debug overlay UI (skip when login panel is active — P14)
            if (Renderer_IsImGuiEnabled() && !ImGuiLogin_IsVisible()) {
                FrameStats stats = Renderer_GetFrameStats();
                ImGui::SetNextWindowPos(ImVec2(10, 10), ImGuiCond_FirstUseEver);
                ImGui::SetNextWindowBgAlpha(0.6f);
                ImGui::Begin("Debug", nullptr, ImGuiWindowFlags_AlwaysAutoResize);
                ImGui::Text("FPS: %.1f", stats.fps);
                ImGui::Text("Frame: %.2f ms", stats.frameTimeMs);
                ImGui::Text("Draws: %u opaque, %u transparent, %u skinned, %u terrain, %u water",
                            stats.drawCallsOpaque, stats.drawCallsTransparent,
                            stats.drawCallsSkinned, stats.drawCallsTerrain, stats.drawCallsWater);
                ImGui::Text("Batches: %u opaque, %u shadow",
                            stats.batchCountOpaque, stats.batchCountShadow);
                if (stats.usingIndirectDraw) {
                    ImGui::Text("Indirect: %u opaque, %u shadow",
                                stats.indirectGroupsOpaque, stats.indirectGroupsShadow);
                }
                ImGui::Text("Frame #: %llu", stats.frameNumber);
                ImGui::Separator();
                ImGui::Text("Camera: (%.1f, %.1f, %.1f)",
                            gCameraPos[0], gCameraPos[1], gCameraPos[2]);
                ImGui::Text("Yaw: %.1f  Pitch: %.1f", gCameraYaw, gCameraPitch);
                ImGui::Separator();
                BloomSettings bloom = Renderer_GetBloomSettings();
                ImGui::Checkbox("Bloom", &bloom.enabled);
                ImGui::SliderFloat("Threshold", &bloom.threshold, 0.0f, 3.0f);
                ImGui::SliderFloat("Intensity", &bloom.intensity, 0.0f, 2.0f);
                Renderer_SetBloomSettings(bloom);
                static float exposure = 1.0f;
                ImGui::SliderFloat("Exposure", &exposure, 0.1f, 4.0f);
                Renderer_SetExposure(exposure);
                ImGui::Separator();
                ImGui::Text("IBL (Image-Based Lighting)");
                ImGui::SliderFloat("IBL Intensity", &iblIntensity, 0.0f, 2.0f);
                ImGui::Separator();
                ImGui::Text("Lights (1 sun + 4 point)");
                static const char* lightNames[] = {"Red", "Blue", "Green", "Warm"};
                for (int i = 0; i < 4; i++) {
                    if (ImGui::TreeNode(lightNames[i])) {
                        ImGui::SliderFloat3("Position", pointLights[i].pos, -10.0f, 10.0f);
                        ImGui::ColorEdit3("Color", pointLights[i].color);
                        ImGui::SliderFloat("Intensity", &pointLights[i].intensity, 0.0f, 20.0f);
                        ImGui::SliderFloat("Radius", &pointLights[i].radius, 1.0f, 30.0f);
                        ImGui::TreePop();
                    }
                }
                // P8a-1: GPU timing
                if (stats.gpuTiming.valid) {
                    ImGui::Separator();
                    ImGui::Text("GPU Timing (ms):");
                    ImGui::Text("  Shadow:    %.2f", stats.gpuTiming.shadowMs);
                    ImGui::Text("  G-Buffer:  %.2f", stats.gpuTiming.gbufferMs);
                    ImGui::Text("  Lighting:  %.2f", stats.gpuTiming.lightingMs);
                    ImGui::Text("  Forward:   %.2f", stats.gpuTiming.forwardMs);
                    ImGui::Text("  Bloom:     %.2f", stats.gpuTiming.bloomMs);
                    ImGui::Text("  Composite: %.2f", stats.gpuTiming.compositeMs);
                    ImGui::Text("  Total GPU: %.2f", stats.gpuTiming.totalGpuMs);
                }
                // P8a-2: Resource stats
                ImGui::Separator();
                ImGui::Text("Resources:");
                ImGui::Text("  Buffers: %u  Textures: %u  Materials: %u",
                            stats.resources.buffersAllocated, stats.resources.texturesAllocated,
                            stats.resources.materialsAllocated);
                ImGui::Text("  Descriptors: %u / %u",
                            stats.resources.descriptorSetsUsed, stats.resources.descriptorSetsMax);
                ImGui::Text("  SSBO Fill: Transform %.0f%%  Joint %.0f%%  Light %.0f%%",
                            stats.resources.transformSSBOPct, stats.resources.jointSSBOPct,
                            stats.resources.lightSSBOPct);
                // P8b-1: Warnings
                if (stats.warnings.transformOverflow || stats.warnings.jointOverflow ||
                    stats.warnings.lightOverflow || stats.warnings.descriptorPoolLow ||
                    stats.warnings.descriptorPoolFull) {
                    ImGui::Separator();
                    ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(1.0f, 0.3f, 0.3f, 1.0f));
                    ImGui::Text("WARNINGS:");
                    if (stats.warnings.transformOverflow)
                        ImGui::Text("  Transform SSBO OVERFLOW (%u/%u)", stats.warnings.transformsUsed, MAX_TRANSFORMS);
                    if (stats.warnings.jointOverflow)
                        ImGui::Text("  Joint SSBO OVERFLOW (%u/%u)", stats.warnings.jointsUsed, MAX_JOINT_MATRICES);
                    if (stats.warnings.lightOverflow)
                        ImGui::Text("  Light SSBO OVERFLOW (%u/256)", stats.warnings.lightsUsed);
                    if (stats.warnings.descriptorPoolFull)
                        ImGui::Text("  Descriptor pool FULL");
                    else if (stats.warnings.descriptorPoolLow)
                        ImGui::Text("  Descriptor pool >90%%");
                    ImGui::PopStyleColor();
                }
                // P8a-3: Stress mode indicator
                if (gStressMode) {
                    ImGui::Separator();
                    ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(1.0f, 1.0f, 0.3f, 1.0f));
                    ImGui::Text("STRESS MODE (F2 to toggle)");
                    ImGui::Text("  +%d draws, +%d materials, +%d skinned",
                                STRESS_SPHERE_COUNT, STRESS_MATERIAL_COUNT, STRESS_SKINNED_COUNT);
                    ImGui::PopStyleColor();
                }
                ImGui::Separator();
                ImGui::TextDisabled("F1 overlay | F2 stress");
                ImGui::End();
            }

            // P14: Handle login panel state (standalone demo — simulate connection)
            if (ImGuiLogin_IsVisible() && ImGuiLogin_GetState() == LoginState::Connecting) {
                // In the standalone engine, simulate a 2-second "connection" then dismiss
                static float sLoginTimer = 0.0f;
                sLoginTimer += dt;
                if (sLoginTimer > 2.0f) {
                    LoginCredentials creds;
                    if (ImGuiLogin_GetCredentials(&creds)) {
                        fprintf(stdout, "[P14] Login: user='%s' grid=%d\n",
                                creds.username, static_cast<int>(creds.grid));
                    }
                    ImGuiLogin_Dismiss();
                    sLoginTimer = 0.0f;
                }
            }

            // Submit sphere draws (P4: 10 spheres sharing 5 materials = instancing demo)
            for (int i = 0; i < NUM_SPHERES; i++) {
                int row = i / NUM_SPHERE_MATERIALS;
                int col = i % NUM_SPHERE_MATERIALS;
                float x = (static_cast<float>(col) - static_cast<float>(NUM_SPHERE_MATERIALS - 1) * 0.5f) * 2.5f;
                float z = -static_cast<float>(row) * 2.5f;
                Mat4 model = mat4Translate({x, 0.0f, z});

                DrawCommand dc;
                dc.vertexBuffer = gSphereVB;
                dc.indexBuffer = gSphereIB;
                dc.indexCount = gSphereIndexCount;
                dc.material = gSphereMaterials[col];
                memcpy(dc.modelMatrix, model.m, sizeof(float) * 16);
                dc.renderLayer = RenderLayer::Opaque;
                Renderer_SubmitDraws(&dc, 1);
            }

            // Submit ground draw
            {
                Mat4 model = Mat4::identity();
                DrawCommand dc;
                dc.vertexBuffer = gGroundVB;
                dc.indexBuffer = gGroundIB;
                dc.indexCount = gGroundIndexCount;
                dc.material = gGroundMaterial;
                memcpy(dc.modelMatrix, model.m, sizeof(float) * 16);
                dc.renderLayer = RenderLayer::Opaque;
                Renderer_SubmitDraws(&dc, 1);
            }

            // M7c: Submit transparent sphere draws
            {
                float positions[NUM_TRANSPARENT][3] = {
                    {-1.5f, 0.5f, 2.0f},
                    { 1.5f, 0.5f, 2.0f},
                };
                for (int i = 0; i < NUM_TRANSPARENT; i++) {
                    Mat4 model = mat4Translate({positions[i][0], positions[i][1], positions[i][2]});
                    DrawCommand dc;
                    dc.vertexBuffer = gSphereVB;
                    dc.indexBuffer = gSphereIB;
                    dc.indexCount = gSphereIndexCount;
                    dc.material = gTransparentMaterials[i];
                    memcpy(dc.modelMatrix, model.m, sizeof(float) * 16);
                    dc.renderLayer = RenderLayer::Transparent;
                    Renderer_SubmitDraws(&dc, 1);
                }
            }

            // M7d: Submit glTF model draws (offset up so it doesn't overlap spheres)
            // P5a: Uses mesh.renderLayer from glTF alphaMode (cite: INT-MAT-001)
            if (gModelLoaded) {
                Mat4 modelOffset = mat4Translate({0.0f, 2.0f, 0.0f});
                for (const auto& mesh : gLoadedModel.meshes) {
                    Mat4 meshMat;
                    memcpy(meshMat.m, mesh.modelMatrix, sizeof(float) * 16);
                    Mat4 finalMat = modelOffset * meshMat;

                    DrawCommand dc;
                    dc.vertexBuffer = mesh.vertexBuffer;
                    dc.indexBuffer = mesh.indexBuffer;
                    dc.indexCount = mesh.indexCount;
                    dc.material = mesh.material;
                    memcpy(dc.modelMatrix, finalMat.m, sizeof(float) * 16);
                    dc.renderLayer = mesh.renderLayer;
                    Renderer_SubmitDraws(&dc, 1);
                }
            }

            // P5c: Terrain draws (cite: INT-ENV-001)
            if (gTerrainLoaded) {
                Renderer_UpdateTerrainLOD(gCameraPos);
                uint32_t terrainDrawCount = 0;
                const DrawCommand* terrainDraws = Renderer_GetTerrainDrawCommands(&terrainDrawCount);
                if (terrainDrawCount > 0) {
                    Renderer_SubmitTerrainDraws(terrainDraws, terrainDrawCount);
                }
            }

            // P7d: Water plane draw (cite: INT-ENV-001)
            {
                Mat4 model = Mat4::identity();
                DrawCommand dc;
                dc.vertexBuffer = gWaterVB;
                dc.indexBuffer = gWaterIB;
                dc.indexCount = gWaterIndexCount;
                dc.material = INVALID_MATERIAL;
                memcpy(dc.modelMatrix, model.m, sizeof(float) * 16);
                dc.renderLayer = RenderLayer::Transparent;
                Renderer_SubmitWaterDraws(&dc, 1);
            }

            // P8a-3: Stress test scene (F2 toggle)
            if (gStressMode) {
                static float stressTime = 0.0f;
                stressTime += dt;

                // 500 opaque spheres in a grid
                for (int i = 0; i < STRESS_SPHERE_COUNT; i++) {
                    int row = i / 25;
                    int col = i % 25;
                    float x = (static_cast<float>(col) - 12.0f) * 2.5f;
                    float z = (static_cast<float>(row) - 10.0f) * 2.5f;
                    float y = sinf(x * 0.3f + stressTime) * cosf(z * 0.3f + stressTime * 0.7f) * 2.0f;
                    Mat4 model = mat4Translate({x, y, z});

                    DrawCommand dc;
                    dc.vertexBuffer = gSphereVB;
                    dc.indexBuffer = gSphereIB;
                    dc.indexCount = gSphereIndexCount;
                    dc.material = gStressMaterials[i % STRESS_MATERIAL_COUNT];
                    memcpy(dc.modelMatrix, model.m, sizeof(float) * 16);
                    dc.renderLayer = RenderLayer::Opaque;
                    Renderer_SubmitDraws(&dc, 1);
                }

                // 10 skinned meshes
                for (int i = 0; i < STRESS_SKINNED_COUNT; i++) {
                    float angle = sinf(stressTime * 2.0f + static_cast<float>(i)) * 0.7854f;
                    Mat4 skin0 = Mat4::identity();
                    float c = cosf(angle), s = sinf(angle);
                    Mat4 skin1;
                    skin1.m[0]  = c;    skin1.m[1]  = s;    skin1.m[2]  = 0.0f; skin1.m[3]  = 0.0f;
                    skin1.m[4]  = -s;   skin1.m[5]  = c;    skin1.m[6]  = 0.0f; skin1.m[7]  = 0.0f;
                    skin1.m[8]  = 0.0f; skin1.m[9]  = 0.0f; skin1.m[10] = 1.0f; skin1.m[11] = 0.0f;
                    skin1.m[12] = 1.5f * s;
                    skin1.m[13] = 1.5f - 1.5f * c;
                    skin1.m[14] = 0.0f;
                    skin1.m[15] = 1.0f;

                    float jointMatrices[2 * 16];
                    memcpy(&jointMatrices[0], skin0.m, 16 * sizeof(float));
                    memcpy(&jointMatrices[16], skin1.m, 16 * sizeof(float));

                    float sx = -15.0f + static_cast<float>(i) * 3.0f;
                    Mat4 armModel = mat4Translate({sx, -1.0f, 10.0f});

                    SkinnedDrawCommand sdc;
                    sdc.vertexBuffer = gArmVB;
                    sdc.indexBuffer = gArmIB;
                    sdc.indexCount = gArmIndexCount;
                    sdc.material = gArmMaterial;
                    memcpy(sdc.modelMatrix, armModel.m, sizeof(float) * 16);
                    sdc.renderLayer = RenderLayer::Opaque;
                    sdc.jointCount = 2;
                    sdc.jointMatrices = jointMatrices;
                    Renderer_SubmitSkinnedDraws(&sdc, 1);
                }
            }

            // P5b: Animated skinned arm (cite: INT-AVA-001)
            {
                static float totalTime = 0.0f;
                totalTime += dt;

                float angle = sinf(totalTime * 2.0f) * 0.7854f;  // +/- 45 degrees

                // Bone 0: identity (root, lower arm)
                Mat4 skin0 = Mat4::identity();

                // Bone 1: joint at y=1.5 — translate to joint, rotate, translate back
                // skinMatrix = globalTransform * inverseBindPose
                // invBind1 = translate(0, -1.5, 0)
                // world1 = translate(0, 1.5, 0) * rotateZ(angle)
                // skin1 = world1 * invBind1
                float c = cosf(angle);
                float s = sinf(angle);
                Mat4 skin1;
                // Combined: T(0,1.5,0) * Rz(angle) * T(0,-1.5,0)
                skin1.m[0]  = c;    skin1.m[1]  = s;    skin1.m[2]  = 0.0f; skin1.m[3]  = 0.0f;
                skin1.m[4]  = -s;   skin1.m[5]  = c;    skin1.m[6]  = 0.0f; skin1.m[7]  = 0.0f;
                skin1.m[8]  = 0.0f; skin1.m[9]  = 0.0f; skin1.m[10] = 1.0f; skin1.m[11] = 0.0f;
                skin1.m[12] = 1.5f * s;
                skin1.m[13] = 1.5f - 1.5f * c;
                skin1.m[14] = 0.0f;
                skin1.m[15] = 1.0f;

                float jointMatrices[2 * 16];
                memcpy(&jointMatrices[0], skin0.m, 16 * sizeof(float));
                memcpy(&jointMatrices[16], skin1.m, 16 * sizeof(float));

                Mat4 armModel = mat4Translate({4.0f, -1.0f, 0.0f});

                SkinnedDrawCommand sdc;
                sdc.vertexBuffer = gArmVB;
                sdc.indexBuffer = gArmIB;
                sdc.indexCount = gArmIndexCount;
                sdc.material = gArmMaterial;
                memcpy(sdc.modelMatrix, armModel.m, sizeof(float) * 16);
                sdc.renderLayer = RenderLayer::Opaque;
                sdc.jointCount = 2;
                sdc.jointMatrices = jointMatrices;
                Renderer_SubmitSkinnedDraws(&sdc, 1);
            }

            Shim_EndFrame();  // calls Renderer_EndFrame() + diag hooks
        }
    }

    destroyStressMaterials();
    if (gModelLoaded) {
        unloadModel(gLoadedModel);
    }
    destroyScene();
    Shim_Shutdown();
    Renderer_Shutdown();
    DestroyWindow(hwnd);
    UnregisterClassW(CLASS_NAME, hInstance);
    return 0;
}
