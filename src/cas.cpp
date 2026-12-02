#include <cpp11.hpp>
#include <string>

extern "C" void projr_blake3_derive(const char*, const unsigned char*,
                                    size_t, unsigned char[32]);

[[cpp11::register]]
std::string cas_blake3_derive(std::string context, cpp11::raws bytes) {
  unsigned char result[32];
  projr_blake3_derive(context.c_str(), RAW(bytes), bytes.size(), result);
  const char hex[] = "0123456789abcdef";
  std::string output(64, '0');
  for (size_t i = 0; i < sizeof(result); ++i) {
    output[2 * i] = hex[result[i] >> 4];
    output[2 * i + 1] = hex[result[i] & 15];
  }
  return output;
}
