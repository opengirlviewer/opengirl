#pragma once
#include "shadow_source_packet.h"
#include <array>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <memory>
#include <utility>

// CPU ownership state. Failure/uncertainty never releases a possibly used
// allocation. The caller supplies real queue-submit, slot-fence and idle results.
template <size_t Slots> class ShadowTicketLifecycle {
public:
    struct Ticket {
        uint64_t sourceGeneration=0;
        std::shared_ptr<ShadowSourcePacket> source;
        std::function<void()> release;
        ~Ticket() { if (release) release(); }
    };
    using Ptr=std::unique_ptr<Ticket>;
    bool stage(Ptr ticket) {
        if (!ticket || pending_ || uncertain_) return false;
        pending_=std::move(ticket); return true;
    }
    bool hasPending() const { return bool(pending_); }
    const ShadowSourcePacket* peekPending() const {
        return pending_ && !uncertain_ ? pending_->source.get() : nullptr;
    }
    bool hasSubmitted(size_t slot) const { return slot<Slots && bool(submitted_[slot]); }
    const ShadowSourcePacket* sourceForRecord() {
        if (!pending_ || uncertain_ || !pending_->source) return nullptr;
        recorded_=true; return pending_->source.get();
    }
    bool cancelUnrecorded() {
        if (!pending_ || uncertain_ || recorded_) return false;
        pending_.reset(); return true;
    }
    bool submit(size_t slot,bool success) {
        if (!pending_ || slot>=Slots) return false;
        if (!success || submitted_[slot]) { uncertain_=true; return false; }
        submitted_[slot]=std::move(pending_);
        recorded_=false; uncertain_=false; return true;
    }
    bool fence(size_t slot,bool success) {
        if (slot>=Slots || !success || !submitted_[slot]) return false;
        submitted_[slot].reset(); return true;
    }
    bool idle(bool success) {
        if (!success) return false;
        for (auto& t:submitted_) t.reset();
        pending_.reset(); uncertain_=false; recorded_=false; return true;
    }
    bool uncertain() const { return uncertain_; }
private:
    Ptr pending_;
    std::array<Ptr,Slots> submitted_{};
    bool uncertain_=false,recorded_=false;
};
