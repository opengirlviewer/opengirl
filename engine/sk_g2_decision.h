#pragma once

/* Pure source predicates shared by the production G2 decision and the engine
 * unit tests. Keeping these tiny truth tables outside draw_builder.cpp makes the
 * transition edges testable without linking the renderer DLL translation unit. */
inline bool skG2BudgetTransitionDirty(bool cheapCurrent,
                                      bool cheapPrevious) noexcept {
    return cheapCurrent || cheapPrevious;
}
