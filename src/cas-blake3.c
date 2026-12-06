// The tree format needs BLAKE3's derive-key mode, which digest does not expose.
// Compile the upstream portable code privately, without platform dispatch.
#define BLAKE3_API static
#define BLAKE3_PRIVATE static
#define blake3_compress_in_place_portable projr_blake3_compress_in_place
#define blake3_compress_xof_portable projr_blake3_compress_xof
#define blake3_hash_many_portable projr_blake3_hash_many
#define blake3_compress_in_place projr_blake3_compress_in_place
#define blake3_compress_xof projr_blake3_compress_xof
#define blake3_hash_many projr_blake3_hash_many
#define blake3_xof_many projr_blake3_xof_many
#define blake3_simd_degree projr_blake3_simd_degree
#include "blake3/blake3_portable.c"
#include "blake3/blake3.c"

size_t projr_blake3_simd_degree(void) {
  return 1;
}

void projr_blake3_xof_many(const uint32_t cv[8], const uint8_t block[64],
                           uint8_t block_len, uint64_t counter, uint8_t flags,
                           uint8_t out[64], size_t outblocks) {
  for (size_t i = 0; i < outblocks; ++i) {
    projr_blake3_compress_xof(cv, block, block_len, counter + i, flags, out + 64 * i);
  }
}

void projr_blake3_derive(const char *context, const unsigned char *input,
                         size_t length, unsigned char result[32]) {
  blake3_hasher hasher;
  blake3_hasher_init_derive_key(&hasher, context);
  blake3_hasher_update(&hasher, input, length);
  blake3_hasher_finalize(&hasher, result, 32);
}

void projr_blake3_init(blake3_hasher *hasher) {
  blake3_hasher_init(hasher);
}

void projr_blake3_update(blake3_hasher *hasher, const void *input,
                         size_t length) {
  blake3_hasher_update(hasher, input, length);
}

void projr_blake3_final(const blake3_hasher *hasher, unsigned char result[32]) {
  blake3_hasher_finalize(hasher, result, 32);
}
