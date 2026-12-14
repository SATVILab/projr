#include <cpp11.hpp>
#include "digest-hex.h"
#include <cerrno>
#include <cstdio>
#include <memory>
#include <string>

#include <fcntl.h>
#include <sys/stat.h>
#ifdef _WIN32
#include <direct.h>
#include <io.h>
#include <windows.h>
#else
#include <unistd.h>
#endif

extern "C" {
#include "blake3/blake3.h"
#include "sha256.h"

void projr_blake3_init(blake3_hasher *hasher);
void projr_blake3_update(blake3_hasher *hasher, const void *input, size_t length);
void projr_blake3_final(const blake3_hasher *hasher, unsigned char result[32]);
}

namespace {

#ifdef _WIN32
typedef std::wstring native_path;

bool to_native(cpp11::r_string path, native_path& out) {
  const std::string utf8 = path;
  int size = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, utf8.c_str(), -1, nullptr, 0);
  if (!size) return false;
  out.assign(size, L'\0');
  if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, utf8.c_str(), -1, &out[0], size))
    return false;
  out.resize(size - 1);
  return true;
}
int open_read(const native_path& path) { return _wopen(path.c_str(), _O_RDONLY | _O_BINARY); }
int open_new(const native_path& path, int) {
  return _wopen(path.c_str(), _O_WRONLY | _O_CREAT | _O_EXCL | _O_BINARY, _S_IREAD | _S_IWRITE);
}
int read_some(int fd, unsigned char* buffer, unsigned size) { return _read(fd, buffer, size); }
int write_some(int fd, const unsigned char* buffer, unsigned size) { return _write(fd, buffer, size); }
int close_fd(int fd) { return _close(fd); }
void remove_path(const native_path& path) { _wremove(path.c_str()); }
#else
typedef std::string native_path;

bool to_native(cpp11::r_string path, native_path& out) {
  out = cpp11::safe[Rf_translateChar](path);
  return true;
}
int open_read(const native_path& path) { return open(path.c_str(), O_RDONLY); }
int open_new(const native_path& path, int mode) {
  // O_EXCL with O_CREAT also refuses an existing link at the destination.
  return open(path.c_str(), O_WRONLY | O_CREAT | O_EXCL, mode);
}
long read_some(int fd, unsigned char* buffer, unsigned size) { return read(fd, buffer, size); }
long write_some(int fd, const unsigned char* buffer, unsigned size) { return write(fd, buffer, size); }
int close_fd(int fd) { return close(fd); }
void remove_path(const native_path& path) { unlink(path.c_str()); }
#endif

// Closes both files on every exit and removes the destination unless the
// copy completed, including when an interrupt unwinds through the loop.
struct Copy {
  int from = -1;
  int to = -1;
  native_path destination;
#ifndef _WIN32
  struct stat opened{};
#endif
  bool created = false;
  bool done = false;
  ~Copy() {
    if (from >= 0) close_fd(from);
    if (to >= 0) close_fd(to);
    if (!created || done) return;
#ifndef _WIN32
    // Another writer can rename a replacement over our open file.
    struct stat current;
    if (lstat(destination.c_str(), &current) != 0 ||
        current.st_dev != opened.st_dev || current.st_ino != opened.st_ino) return;
#endif
    remove_path(destination);
  }
};

}  // namespace

// Stream `from` into a new file `to` and hash the bytes written. Returns the
// BLAKE3 and (optionally) SHA-256 hex digests of the copy.
[[cpp11::register]]
cpp11::strings copy_hash_cpp(cpp11::strings from_path, cpp11::strings to_path, bool sha256) {
  if (from_path.size() != 1 || to_path.size() != 1)
    cpp11::stop("Expected one source and one destination path.");
  cpp11::r_string from = from_path[0];
  cpp11::r_string to = to_path[0];
  if (from == NA_STRING || to == NA_STRING) cpp11::stop("Could not copy file: NA");
  const char* from_label = CHAR(from);
  const char* to_label = CHAR(to);
  native_path source;
  Copy copy;
  if (!to_native(from, source) || !to_native(to, copy.destination))
    cpp11::stop("Could not copy file: %s", from_label);

  copy.from = open_read(source);
  if (copy.from < 0) cpp11::stop("Could not read file: %s", from_label);
  int mode = 0666;
#ifndef _WIN32
  // Keep the source permissions, as a file system copy does.
  struct stat info;
  if (fstat(copy.from, &info) == 0) mode = info.st_mode & 0777;
#endif
  copy.to = open_new(copy.destination, mode);
  if (copy.to < 0) {
    if (errno == EEXIST) cpp11::stop("Destination already exists: %s", to_label);
    cpp11::stop("Could not create file: %s", to_label);
  }
#ifdef _WIN32
  copy.created = true;
#else
  // If we cannot establish ownership, leave the name alone on failure.
  copy.created = fstat(copy.to, &copy.opened) == 0;
#endif

  blake3_hasher blake3;
  projr_blake3_init(&blake3);
  PROJR_SHA256_CTX context;
  if (sha256) projr_sha256_init(&context);

  unsigned char buffer[65536];
  for (;;) {
    cpp11::check_user_interrupt();
    long count = read_some(copy.from, buffer, sizeof(buffer));
    if (count < 0) {
      if (errno == EINTR) continue;
      cpp11::stop("Could not read file: %s", from_label);
    }
    if (count == 0) break;
    long offset = 0;
    while (offset < count) {
      long written = write_some(copy.to, buffer + offset, (unsigned)(count - offset));
      if (written < 0 && errno == EINTR) continue;
      if (written <= 0) cpp11::stop("Could not write file: %s", to_label);
      offset += written;
    }
    projr_blake3_update(&blake3, buffer, (size_t)count);
    if (sha256) projr_sha256_update(&context, buffer, (size_t)count);
  }
  int status = close_fd(copy.to);
  copy.to = -1;
  if (status != 0) cpp11::stop("Could not write file: %s", to_label);
  copy.done = true;

  unsigned char digest[32];
  projr_blake3_final(&blake3, digest);
  cpp11::writable::strings out(2);
  out[0] = projr_digest_hex(digest, sizeof(digest));
  if (sha256) {
    projr_sha256_final(digest, &context);
    out[1] = projr_digest_hex(digest, sizeof(digest));
  } else {
    out[1] = NA_STRING;
  }
  out.names() = {"blake3", "sha256"};
  return out;
}

// Rollback must not remove a new file or the contents of a directory.
// R's file.remove() cannot remove even an empty directory on Windows.
[[cpp11::register]]
bool dir_remove_empty(cpp11::strings paths) {
  if (paths.size() != 1) cpp11::stop("Expected one directory path.");
  const cpp11::r_string path = paths[0];
  native_path dir;
  if (path == NA_STRING || !to_native(path, dir)) return false;
#ifdef _WIN32
  return _wrmdir(dir.c_str()) == 0;
#else
  return rmdir(dir.c_str()) == 0;
#endif
}
