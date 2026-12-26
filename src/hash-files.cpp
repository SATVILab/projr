#include <cpp11.hpp>
#include "digest-hex.h"
#include <R_ext/Utils.h>
#include <algorithm>
#include <atomic>
#include <chrono>
#include <cmath>
#include <condition_variable>
#include <cstdio>
#include <cstring>
#include <memory>
#include <mutex>
#include <string>
#include <thread>
#include <vector>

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

namespace {

enum class Algo { Blake3, Sha256, Md5 };

#ifdef _WIN32
using NativePath = std::wstring;
#else
using NativePath = std::string;
#endif

NativePath to_native_path(cpp11::r_string path) {
#ifdef _WIN32
  const std::string utf8 = path;
  int size = MultiByteToWideChar(
      CP_UTF8, MB_ERR_INVALID_CHARS, utf8.c_str(), -1, nullptr, 0);
  if (!size) return std::wstring();
  std::wstring wide(static_cast<size_t>(size), L'\0');
  if (!MultiByteToWideChar(
          CP_UTF8, MB_ERR_INVALID_CHARS, utf8.c_str(), -1, &wide[0], size)) {
    return std::wstring();
  }
  return wide;
#else
  return std::string(cpp11::safe[Rf_translateChar](path));
#endif
}

std::FILE* open_binary_native(const NativePath& path, bool write = false) {
#ifdef _WIN32
  if (path.empty()) return nullptr;
  return _wfopen(path.c_str(), write ? L"wb" : L"rb");
#else
  return std::fopen(path.c_str(), write ? "wb" : "rb");
#endif
}

template <typename CheckInterrupt>
bool hash_one_file(
    const NativePath& path,
    Algo algo,
    unsigned char* buffer,
    size_t buffer_size,
    std::string& out_hex,
    CheckInterrupt check_interrupt) {
  std::unique_ptr<std::FILE, int (*)(std::FILE*)> file(
      open_binary_native(path), std::fclose);
  if (!file) return false;

  if (algo == Algo::Blake3) {
    blake3_hasher hasher;
    projr_blake3_init(&hasher);
    size_t count;
    do {
      if (check_interrupt()) return false;
      count = std::fread(buffer, 1, buffer_size, file.get());
      if (count > 0) projr_blake3_update(&hasher, buffer, count);
    } while (count == buffer_size);
    if (std::ferror(file.get())) return false;
    unsigned char digest[32];
    projr_blake3_final(&hasher, digest);
    out_hex = projr_digest_hex(digest, sizeof(digest));
    return true;
  } else if (algo == Algo::Sha256) {
    PROJR_SHA256_CTX context;
    projr_sha256_init(&context);
    size_t count;
    do {
      if (check_interrupt()) return false;
      count = std::fread(buffer, 1, buffer_size, file.get());
      if (count > 0) projr_sha256_update(&context, buffer, count);
    } while (count == buffer_size);
    if (std::ferror(file.get())) return false;
    unsigned char digest[32];
    projr_sha256_final(digest, &context);
    out_hex = projr_digest_hex(digest, sizeof(digest));
    return true;
  } else {
    MD5_CTX context;
    projr_md5_init(&context);
    size_t count;
    do {
      if (check_interrupt()) return false;
      count = std::fread(buffer, 1, buffer_size, file.get());
      if (count > 0) projr_md5_update(&context, buffer, count);
    } while (count == buffer_size);
    if (std::ferror(file.get())) return false;
    unsigned char digest[16];
    projr_md5_final(digest, &context);
    out_hex = projr_digest_hex(digest, sizeof(digest));
    return true;
  }
}

void check_interrupt_fn(void* /*dummy*/) {
  R_CheckUserInterrupt();
}

bool pending_user_interrupt() {
  return !R_ToplevelExec(check_interrupt_fn, nullptr);
}

void atomic_fetch_min(std::atomic<size_t>& target, size_t value) {
  size_t current = target.load(std::memory_order_relaxed);
  while (value < current &&
         !target.compare_exchange_weak(
             current, value, std::memory_order_relaxed)) {
  }
}

struct ThreadJoiner {
  std::vector<std::thread>& threads;
  std::atomic<bool>& cancel;
  ~ThreadJoiner() {
    cancel.store(true, std::memory_order_relaxed);
    for (auto& t : threads) {
      if (t.joinable()) t.join();
    }
  }
};

struct WorkerDoneGuard {
  std::mutex& mtx;
  std::condition_variable& cv;
  size_t& finished;
  ~WorkerDoneGuard() {
    {
      std::lock_guard<std::mutex> lock(mtx);
      ++finished;
    }
    cv.notify_one();
  }
};

}  // namespace

[[cpp11::register]]
cpp11::strings hash_files_cpp(cpp11::strings paths, std::string algorithm, int threads) {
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

  const size_t n = static_cast<size_t>(paths.size());
  if (n == 0) {
    return cpp11::writable::strings(static_cast<R_xlen_t>(0));
  }

  std::vector<NativePath> native_paths;
  native_paths.reserve(n);
  for (R_xlen_t i = 0; i < paths.size(); ++i) {
    auto path = paths[i];
    if (path == NA_STRING) cpp11::stop("Could not hash file: NA");
    native_paths.push_back(to_native_path(path));
  }

  constexpr size_t kBufferSize = 65536;

  if (threads <= 1 || n <= 1) {
    cpp11::writable::strings hashes(paths.size());
    std::vector<unsigned char> buffer(kBufferSize);
    for (size_t i = 0; i < n; ++i) {
      std::string hex;
      bool success = hash_one_file(
          native_paths[i],
          algo,
          buffer.data(),
          buffer.size(),
          hex,
          []() -> bool {
            cpp11::check_user_interrupt();
            return false;
          });
      if (!success) {
        auto path = paths[static_cast<R_xlen_t>(i)];
        cpp11::stop("Could not hash file: %s", CHAR(path));
      }
      hashes[static_cast<R_xlen_t>(i)] = hex;
    }
    return hashes;
  }

  const size_t n_threads = std::min(static_cast<size_t>(threads), n);
  std::vector<std::string> results(n);
  std::vector<char> ok(n, 0);
  std::atomic<size_t> next_index(0);
  std::atomic<size_t> first_error(n);
  std::atomic<bool> cancel(false);

  std::mutex done_mutex;
  std::condition_variable done_cv;
  size_t finished_workers = 0;

  std::vector<std::thread> workers;
  workers.reserve(n_threads);
  {
    ThreadJoiner joiner{workers, cancel};
    for (size_t w = 0; w < n_threads; ++w) {
      workers.emplace_back([&]() {
        WorkerDoneGuard done_guard{done_mutex, done_cv, finished_workers};
        try {
          std::vector<unsigned char> buffer(kBufferSize);
          while (!cancel.load(std::memory_order_relaxed)) {
            const size_t idx = next_index.fetch_add(1, std::memory_order_relaxed);
            if (idx >= n || idx >= first_error.load(std::memory_order_relaxed)) {
              break;
            }
            std::string hex;
            bool success = hash_one_file(
                native_paths[idx],
                algo,
                buffer.data(),
                buffer.size(),
                hex,
                [&]() -> bool {
                  return cancel.load(std::memory_order_relaxed) ||
                         idx > first_error.load(std::memory_order_relaxed);
                });
            if (success) {
              results[idx] = std::move(hex);
              ok[idx] = 1;
            } else if (!cancel.load(std::memory_order_relaxed)) {
              atomic_fetch_min(first_error, idx);
            }
          }
        } catch (...) {
          cancel.store(true, std::memory_order_relaxed);
        }
      });
    }

    bool interrupted = false;
    while (true) {
      {
        std::unique_lock<std::mutex> lock(done_mutex);
        if (done_cv.wait_for(
                lock,
                std::chrono::milliseconds(50),
                [&]() { return finished_workers == n_threads; })) {
          break;
        }
      }
      if (pending_user_interrupt()) {
        interrupted = true;
        cancel.store(true, std::memory_order_relaxed);
        break;
      }
    }

    for (auto& t : workers) {
      if (t.joinable()) t.join();
    }

    if (interrupted) {
      cpp11::check_user_interrupt();
      cpp11::stop("User interrupt");
    }
  }

  for (size_t i = 0; i < n; ++i) {
    if (!ok[i]) {
      auto path = paths[static_cast<R_xlen_t>(i)];
      cpp11::stop("Could not hash file: %s", CHAR(path));
    }
  }

  cpp11::writable::strings hashes(paths.size());
  for (size_t i = 0; i < n; ++i) {
    hashes[static_cast<R_xlen_t>(i)] = results[i];
  }
  return hashes;
}

// Carry the SHA-256 state between bounded reads without retaining the payload.
[[cpp11::register]]
cpp11::raws sha256_stream_cpp(cpp11::raws state, cpp11::raws bytes, bool finish) {
  PROJR_SHA256_CTX ctx{};
  if (state.size() == 0) {
    projr_sha256_init(&ctx);
  } else {
    if (state.size() != sizeof(ctx)) cpp11::stop("Invalid SHA-256 stream state.");
    std::memcpy(&ctx, RAW(state), sizeof(ctx));
    if (ctx.buflen >= sizeof(ctx.buffer)) cpp11::stop("Invalid SHA-256 buffer length.");
  }
  projr_sha256_update(&ctx, RAW(bytes), bytes.size());
  if (finish) {
    cpp11::writable::raws result(32);
    projr_sha256_final(RAW(result), &ctx);
    return result;
  }
  cpp11::writable::raws next(sizeof(ctx));
  std::memcpy(RAW(next), &ctx, sizeof(ctx));
  return next;
}

// Bind each upload checksum to the exact buffers used for its manifest hash.
// ZIP members precede binary files; only binary files need part checkpoints.
[[cpp11::register]]
cpp11::list split_hash_cpp(cpp11::strings paths, cpp11::strings algorithms,
                           cpp11::strings checks, cpp11::doubles sizes,
                           cpp11::doubles limits) {
  const R_xlen_t zipped = paths.size() - checks.size();
  if (zipped < 0 || algorithms.size() != paths.size() ||
      sizes.size() != checks.size() || limits.size() != checks.size()) {
    cpp11::stop("Invalid split file plan.");
  }
  cpp11::writable::strings hashes(paths.size()), manifest(paths.size());
  std::vector<unsigned char> buffer(65536);
  using File = std::unique_ptr<std::FILE, int (*)(std::FILE*)>;
  for (R_xlen_t i = 0; i < paths.size(); ++i) {
    File source(open_binary_native(to_native_path(paths[i])), std::fclose);
    if (!source) cpp11::stop("Could not open split file.");
    const R_xlen_t j = i - zipped;
    File checkpoints(nullptr, std::fclose);
    double limit = 0;
    if (j >= 0) {
      limit = limits[j];
      if (!(limit >= 1 && limit == std::floor(limit) && std::isfinite(limit))) {
        cpp11::stop("Invalid split part size.");
      }
      checkpoints.reset(open_binary_native(to_native_path(checks[j]), true));
      if (!checkpoints) cpp11::stop("Could not open split checkpoints.");
    }
    const std::string algorithm = algorithms[i];
    PROJR_SHA256_CTX sha;
    blake3_hasher blake;
    MD5_CTX md5;
    projr_sha256_init(&sha);
    if (algorithm == "blake3") projr_blake3_init(&blake);
    else if (algorithm == "md5") projr_md5_init(&md5);
    else if (algorithm != "sha256") cpp11::stop("Invalid split hash algorithm.");

    double total = 0, left = limit;
    unsigned char digest[32];
    for (;;) {
      cpp11::check_user_interrupt();
      const size_t n = checkpoints && left < buffer.size() ?
          static_cast<size_t>(left) : buffer.size();
      const size_t count = std::fread(buffer.data(), 1, n, source.get());
      if (std::ferror(source.get())) cpp11::stop("Could not read split file.");
      if (!count) break;
      total += count;
      projr_sha256_update(&sha, buffer.data(), count);
      if (algorithm == "blake3") projr_blake3_update(&blake, buffer.data(), count);
      if (algorithm == "md5") projr_md5_update(&md5, buffer.data(), count);
      if (checkpoints) {
        left -= count;
        if (total > sizes[j]) cpp11::stop("Changed split file size.");
        if (!left || total == sizes[j]) {
          PROJR_SHA256_CTX copy = sha;
          projr_sha256_final(digest, &copy);
          if (std::fwrite(digest, 1, 32, checkpoints.get()) != 32) {
            cpp11::stop("Could not write split checkpoints.");
          }
          left = limit;
        }
      }
    }
    if (checkpoints) {
      if (total != sizes[j]) cpp11::stop("Changed split file size.");
      if (std::fclose(checkpoints.release())) cpp11::stop("Could not close split checkpoints.");
    }
    projr_sha256_final(digest, &sha);
    hashes[i] = projr_digest_hex(digest, 32);
    if (algorithm == "blake3") projr_blake3_final(&blake, digest);
    if (algorithm == "md5") projr_md5_final(digest, &md5);
    manifest[i] = projr_digest_hex(digest, algorithm == "md5" ? 16 : 32);
  }
  using namespace cpp11::literals;
  return cpp11::writable::list({"hashes"_nm = hashes, "manifest"_nm = manifest});
}
