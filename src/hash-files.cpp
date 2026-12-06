#include <cpp11.hpp>
#include <cstdio>
#include <memory>
#include <string>

#ifdef _WIN32
#include <windows.h>
#endif

extern "C" {
#include "blake3/blake3.h"
#include "md5.h"
#include "sha256.h"

void projr_blake3_init(blake3_hasher *hasher);
void projr_blake3_update(blake3_hasher *hasher, const void *input, size_t length);
void projr_blake3_final(const blake3_hasher *hasher, unsigned char result[32]);
}

static std::FILE* open_binary(cpp11::r_string path) {
#ifdef _WIN32
  const std::string utf8 = path;
  int size = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, utf8.c_str(), -1, nullptr, 0);
  if (!size) return nullptr;
  std::wstring wide(size, L'\0');
  if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, utf8.c_str(), -1, &wide[0], size))
    return nullptr;
  return _wfopen(wide.c_str(), L"rb");
#else
  return std::fopen(cpp11::safe[Rf_translateChar](path), "rb");
#endif
}

static std::string to_hex(const unsigned char* digest, size_t len) {
  const char hex[] = "0123456789abcdef";
  std::string out(len * 2, '0');
  for (size_t j = 0; j < len; ++j) {
    out[j * 2] = hex[digest[j] >> 4];
    out[j * 2 + 1] = hex[digest[j] & 15];
  }
  return out;
}

[[cpp11::register]]
cpp11::strings hash_files_cpp(cpp11::strings paths, std::string algorithm) {
  enum class Algo { Blake3, Sha256, Md5 };
  Algo algo;
  if (algorithm == "blake3") {
    algo = Algo::Blake3;
  } else if (algorithm == "sha256") {
    algo = Algo::Sha256;
  } else if (algorithm == "md5") {
    algo = Algo::Md5;
  } else {
    cpp11::stop("Unknown hash algorithm: %s", algorithm.c_str());
  }

  cpp11::writable::strings hashes(paths.size());
  unsigned char buffer[65536];

  for (R_xlen_t i = 0; i < paths.size(); ++i) {
    auto path = paths[i];
    if (path == NA_STRING) cpp11::stop("Could not hash file: NA");
    std::unique_ptr<std::FILE, int (*)(std::FILE*)> file(open_binary(path), std::fclose);
    if (!file) cpp11::stop("Could not hash file: %s", CHAR(path));

    if (algo == Algo::Blake3) {
      blake3_hasher hasher;
      projr_blake3_init(&hasher);
      size_t count;
      do {
        cpp11::check_user_interrupt();
        count = std::fread(buffer, 1, sizeof(buffer), file.get());
        if (count > 0) projr_blake3_update(&hasher, buffer, count);
      } while (count == sizeof(buffer));
      if (std::ferror(file.get())) cpp11::stop("Could not hash file: %s", CHAR(path));
      unsigned char digest[32];
      projr_blake3_final(&hasher, digest);
      hashes[i] = to_hex(digest, sizeof(digest));
    } else if (algo == Algo::Sha256) {
      PROJR_SHA256_CTX context;
      projr_sha256_init(&context);
      size_t count;
      do {
        cpp11::check_user_interrupt();
        count = std::fread(buffer, 1, sizeof(buffer), file.get());
        if (count > 0) projr_sha256_update(&context, buffer, count);
      } while (count == sizeof(buffer));
      if (std::ferror(file.get())) cpp11::stop("Could not hash file: %s", CHAR(path));
      unsigned char digest[32];
      projr_sha256_final(digest, &context);
      hashes[i] = to_hex(digest, sizeof(digest));
    } else {
      MD5_CTX context;
      projr_md5_init(&context);
      size_t count;
      do {
        cpp11::check_user_interrupt();
        count = std::fread(buffer, 1, sizeof(buffer), file.get());
        projr_md5_update(&context, buffer, count);
      } while (count == sizeof(buffer));
      if (std::ferror(file.get())) cpp11::stop("Could not hash file: %s", CHAR(path));
      unsigned char digest[16];
      projr_md5_final(digest, &context);
      hashes[i] = to_hex(digest, sizeof(digest));
    }
  }
  return hashes;
}
