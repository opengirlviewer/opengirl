#include "scene_graph.h"
#include <cstdio>
#include <stdexcept>

static void require(bool b, const char* message) { if (!b) throw std::runtime_error(message); }
int main() {
    SceneGraph scene;
    scene.setActive(true);
    float camera[3] = {}, joints[16] = {};
    joints[0] = joints[5] = joints[10] = joints[15] = 1;
    SkinnedDrawCommand cmd;
    cmd.vertexBuffer = 10; cmd.indexBuffer = 20; cmd.indexCount = 3;
    // The real system-eye path is root-attributed. Even valid palette/buffers
    // must not let it retire a cloud by itself.
    scene.addSkinnedWithPalette(1, 100, &cmd, 0, 0, 1);
    scene.updateJoints(1, joints, 1);
    scene.commit(camera, nullptr);
    require(scene.snapshotCommittedSkinnedAvatarIds(nullptr, 0) == 1, "eye NEGCTL is not live");
    require(scene.snapshotCommittedSkinnedBodyAvatarIds(nullptr, 0) == 0, "eyes counted as body");
    // A one-joint attachment is a valid body contribution; joint-count
    // heuristics must not exclude it. Test the actual production commit path.
    scene.addSkinnedWithPalette(1, 200, &cmd, 0, 0, 2);
    scene.commit(camera, nullptr);
    uint32_t id = 999;
    require(scene.snapshotCommittedSkinnedBodyAvatarIds(&id, 1) == 1 && id == 1, "body not witnessed");
    require(scene.committedSkinnedDrawParts(1) == 1, "eye leaked into body count");
    scene.commit(camera, nullptr);
    require(scene.committedSkinnedDrawParts(1) == 1, "clean retained frame lost body proof");
    scene.removeSkinnedMeshRange(1, 200, 1);
    scene.addSkinnedWithPalette(1, 300, &cmd, 0, 0, 3, true);
    scene.commit(camera, nullptr);
    require(scene.snapshotCommittedSkinnedBodyAvatarIds(nullptr, 0) == 0, "removed body/highlight retained proof");
    auto invalid = cmd; invalid.vertexBuffer = INVALID_BUFFER;
    scene.addSkinnedWithPalette(1, 400, &invalid, 0, 0, 4);
    invalid = cmd; invalid.indexCount = 0;
    scene.addSkinnedWithPalette(1, 500, &invalid, 0, 0, 5);
    scene.addSkinnedWithPalette(9, 600, &cmd, 0, 0, 10); // no palette/joints
    scene.commit(camera, nullptr);
    require(scene.snapshotCommittedSkinnedBodyAvatarIds(nullptr, 0) == 0, "invalid draw counted as body");
    scene.addSkinnedWithPalette(1, 700, &cmd, 0, 0, 7);
    scene.commit(camera, nullptr);
    require(scene.snapshotCommittedSkinnedBodyAvatarIds(nullptr, 0) == 1, "true count/cap contract");
    scene.removeSkinnedByBuffer(cmd.vertexBuffer, cmd.indexBuffer, nullptr);
    scene.commit(camera, nullptr);
    require(scene.snapshotCommittedSkinnedBodyAvatarIds(nullptr, 0) == 0, "GPU buffer retirement retained proof");
    scene.clear();
    require(scene.snapshotCommittedSkinnedBodyAvatarIds(nullptr, 0) == 0, "scene clear retained proof");
    std::puts("CLOUD-DRAWN PASS: body, one joint, retained frame, removal, highlight, buffers, palette, indices, cap, retirement, clear; eye-only NEGCTL fires");
}
