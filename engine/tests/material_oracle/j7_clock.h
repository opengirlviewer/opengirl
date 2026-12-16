#pragma once
#include "j7_fixture.h"
#ifdef __cplusplus
namespace jr {
// Validation-only fixed shader input. QPC and steady_clock are never replaced.
void j7ClockSeal();
void j7ClockStart();
float j7ShaderTime(float elapsed);
void j7ClockAfterWrite(uint64_t snapshot,uint64_t write,uint64_t buffer,const void*,uint64_t bytes);
}
#endif
