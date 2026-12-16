/* [BETAGATE] SHA-256 for the beta updater (item 42, 2026-12-06).
 * Plain C, no OS calls, so the selftest runs it on any box. The viewer hashes the installer while it
 * streams to disk and again from disk before it is run (DESIGN.md sec 5). */
#ifndef BG_SHA256_H
#define BG_SHA256_H
#include <stddef.h>
#include <stdint.h>

typedef struct {
    uint32_t h[8];
    uint64_t total;      /* bytes fed so far */
    uint8_t  buf[64];
    uint32_t used;       /* bytes waiting in buf */
} bg_sha256_ctx;

size_t bg_sha256_ctx_size(void);
void   bg_sha256_init(bg_sha256_ctx *c);
void   bg_sha256_update(bg_sha256_ctx *c, const uint8_t *p, size_t n);
void   bg_sha256_final(bg_sha256_ctx *c, uint8_t out[32]);

#endif
