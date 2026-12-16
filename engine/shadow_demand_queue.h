#pragma once
#include <algorithm>
#include <chrono>
#include <condition_variable>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <mutex>
#include <unordered_set>
#include <utility>

// Bounded native change-event queue. One safe-FFI waiter blocks here; it never
// adds a Haskell render-frame poll. Failed eligible demand can be rearmed after
// the existing mesh worker's backoff without occupying a fetch worker.
template<class UUID,class Hash,size_t Capacity=2048>
class ShadowDemandQueue {
    using Clock=std::chrono::steady_clock;
    struct Entry { UUID uuid; uint64_t epoch; Clock::time_point ready; };
public:
    bool offer(const UUID& uuid) {
        std::lock_guard<std::mutex> lock(mx_);
        if (stopped_ || seen_.find(uuid)!=seen_.end()) return false;
        if (seen_.size()>=Capacity || queue_.size()>=Capacity) {
            ++overflow_; return false;
        }
        seen_.insert(uuid);
        queue_.push_back({uuid,epoch_,Clock::now()});
        cv_.notify_one(); return true;
    }
    void forget(const UUID& uuid) {
        std::lock_guard<std::mutex> lock(mx_);
        seen_.erase(uuid);
        queue_.erase(std::remove_if(queue_.begin(),queue_.end(),
            [&](const Entry& e){return e.uuid==uuid;}),queue_.end());
        cv_.notify_one();
    }
    bool active(const UUID& uuid,uint64_t epoch) const {
        std::lock_guard<std::mutex> lock(mx_);
        return !stopped_ && epoch==epoch_ && seen_.find(uuid)!=seen_.end();
    }
    bool waitPop(std::pair<UUID,uint64_t>& out) {
        std::unique_lock<std::mutex> lock(mx_);
        for (;;) {
            if (stopped_) return false;
            auto ready=queue_.end();
            auto earliest=Clock::time_point::max();
            const auto now=Clock::now();
            for (auto it=queue_.begin();it!=queue_.end();++it) {
                if (it->ready<=now) { ready=it; break; }
                earliest=std::min(earliest,it->ready);
            }
            if (ready!=queue_.end()) {
                out=std::make_pair(ready->uuid,ready->epoch);
                queue_.erase(ready); return true;
            }
            if (earliest==Clock::time_point::max()) cv_.wait(lock);
            else cv_.wait_until(lock,earliest);
        }
    }
    bool tryPop(std::pair<UUID,uint64_t>& out) {
        std::lock_guard<std::mutex> lock(mx_);
        const auto now=Clock::now();
        auto it=std::find_if(queue_.begin(),queue_.end(),
            [&](const Entry& e){return e.ready<=now;});
        if (it==queue_.end()) return false;
        out={it->uuid,it->epoch}; queue_.erase(it); return true;
    }
    void clear() {
        std::lock_guard<std::mutex> lock(mx_);
        queue_.clear(); seen_.clear(); ++epoch_; overflow_=0;
        cv_.notify_all();
    }
    void stop() {
        std::lock_guard<std::mutex> lock(mx_);
        stopped_=true; queue_.clear(); seen_.clear(); ++epoch_;
        cv_.notify_all();
    }
    void start() {
        std::lock_guard<std::mutex> lock(mx_);
        queue_.clear(); seen_.clear(); ++epoch_; stopped_=false;
        cv_.notify_all();
    }
    uint64_t epoch() const {
        std::lock_guard<std::mutex> lock(mx_); return epoch_;
    }
    bool rearmIfCurrent(const UUID& uuid,uint64_t epoch,uint32_t delayMs=0) {
        std::lock_guard<std::mutex> lock(mx_);
        if (stopped_ || epoch!=epoch_ || seen_.find(uuid)==seen_.end()) return false;
        const auto requested=Clock::now()+std::chrono::milliseconds(delayMs);
        for (auto& e:queue_) if (e.uuid==uuid && e.epoch==epoch) {
            e.ready=std::min(e.ready,requested); cv_.notify_one(); return true;
        }
        if (queue_.size()>=Capacity) { ++overflow_; return false; }
        queue_.push_back({uuid,epoch,requested});
        cv_.notify_one(); return true;
    }
    void stats(uint32_t out[3]) const {
        std::lock_guard<std::mutex> lock(mx_);
        out[0]=static_cast<uint32_t>(queue_.size());
        out[1]=static_cast<uint32_t>(seen_.size());
        out[2]=overflow_;
    }
private:
    mutable std::mutex mx_;
    std::condition_variable cv_;
    std::deque<Entry> queue_;
    std::unordered_set<UUID,Hash> seen_;
    uint64_t epoch_=1;
    bool stopped_=false;
    uint32_t overflow_=0;
};
