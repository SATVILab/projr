#ifndef PROJR_DIGEST_HEX_H
#define PROJR_DIGEST_HEX_H

#include <cstddef>
#include <string>

inline std::string projr_digest_hex(const unsigned char* digest, std::size_t len) {
  const char digits[] = "0123456789abcdef";
  std::string out(2 * len, '0');
  for (std::size_t i = 0; i < len; ++i) {
    out[2 * i] = digits[digest[i] >> 4];
    out[2 * i + 1] = digits[digest[i] & 15];
  }
  return out;
}

#endif
