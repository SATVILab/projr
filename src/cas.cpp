#include <cpp11.hpp>
#include "digest-hex.h"
#include <string>

extern "C" void projr_blake3_derive(const char*, const unsigned char*,
                                    size_t, unsigned char[32]);

[[cpp11::register]]
std::string cas_blake3_derive(std::string context, cpp11::raws bytes) {
  unsigned char result[32];
  projr_blake3_derive(context.c_str(), RAW(bytes), bytes.size(), result);
  return projr_digest_hex(result, sizeof(result));
}
