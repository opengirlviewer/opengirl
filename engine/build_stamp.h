#pragma once

// [LINEAGE] Build-provenance stamp — 2026-08-01.
//
// A running engine binary must be able to say WHICH commit it was built from.
// Every cross-machine A/B, every "is the DLL current?" question, and every
// merge-chain post-mortem so far has had to infer that from a file hash or a
// timestamp, both of which are one deploy-copy away from lying.
//
// bghGitSha() returns the short git sha the engine was COMPILED at, or the
// literal string "unknown" when the build had no git context (source tarball,
// exported tree, detached CI checkout). It is never null and never fails.
//
// The value is injected by CMake as -DBGH_GIT_SHA=<token> on exactly ONE
// translation unit (build_stamp.cpp) so that re-stamping a new sha rebuilds a
// single small file plus the link, not all ~60 engine TUs.
const char* bghGitSha();
