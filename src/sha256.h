#ifndef PROJR_SHA256_H
#define PROJR_SHA256_H

#include <stddef.h>
#include <stdint.h>

typedef struct {
  uint32_t state[8];
  uint64_t bitlen;
  uint8_t buffer[64];
  size_t buflen;
} PROJR_SHA256_CTX;

extern void projr_sha256_init(PROJR_SHA256_CTX *ctx);
extern void projr_sha256_update(PROJR_SHA256_CTX *ctx, const void *data, size_t size);
extern void projr_sha256_final(unsigned char result[32], PROJR_SHA256_CTX *ctx);

#endif
