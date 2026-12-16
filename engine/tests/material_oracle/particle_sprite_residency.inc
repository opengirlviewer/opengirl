bool TextureManager::isPublishedTextureHandle(TextureHandle handle) const {
    if (handle == INVALID_TEXTURE) return false;
    std::shared_lock<std::shared_mutex> lock(m_lookupMutex);
    for (const auto& entry : m_textureMap)
        if (entry.second == handle) return true;
    return false;
}
void TextureManager::publishedTextureHandles(const TextureHandle* handles, size_t n, bool* out) const {
    for (size_t i = 0; i < n; ++i) out[i] = false;
    if (n > kPublishedBatchMax) {   // defined fallback: today's per-handle walk, never a skip
        for (size_t i = 0; i < n; ++i) out[i] = isPublishedTextureHandle(handles[i]);
        return;
    }
    std::pair<TextureHandle, uint32_t> q[kPublishedBatchMax];   // (handle, index), sorted by handle
    size_t m = 0;
    for (size_t i = 0; i < n; ++i)
        if (handles[i] != INVALID_TEXTURE) q[m++] = {handles[i], (uint32_t)i};
    if (m == 0) return;
    std::sort(q, q + m);
    size_t left = m;   // queries not yet answered; the pass stops once all are
    std::shared_lock<std::shared_mutex> lock(m_lookupMutex);
    for (const auto& entry : m_textureMap) {
        auto it = std::lower_bound(q, q + m, std::make_pair(entry.second, (uint32_t)0));
        for (; it != q + m && it->first == entry.second; ++it)
            if (!out[it->second]) { out[it->second] = true; --left; }
        if (left == 0) break;
    }
}
