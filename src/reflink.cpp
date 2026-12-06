#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif

#include <cpp11.hpp>
#include <string>

#if defined(__APPLE__)
#include <sys/clonefile.h>
#include <sys/stat.h>
#elif defined(__linux__)
#include <cerrno>
#include <fcntl.h>
#include <linux/fs.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

// Clone or in-kernel copy one regular file from `from` to `to`.
// Creates `to` exclusively; on any failure removes any partial destination
// it created and returns FALSE so the R caller falls back to fs::file_copy().
[[cpp11::register]]
bool file_clone_cpp(cpp11::strings from, cpp11::strings to) {
  if (from.size() != 1 || to.size() != 1) return false;
  const cpp11::r_string from_r = from[0];
  const cpp11::r_string to_r = to[0];
  if (from_r == NA_STRING || to_r == NA_STRING) return false;

#if defined(__APPLE__)
  const std::string src_path(cpp11::safe[Rf_translateChar](from_r));
  const std::string dst_path(cpp11::safe[Rf_translateChar](to_r));
  struct stat st;
  if (lstat(src_path.c_str(), &st) != 0 || !S_ISREG(st.st_mode)) {
    return false;
  }
  return clonefile(src_path.c_str(), dst_path.c_str(), CLONE_NOFOLLOW) == 0;
#elif defined(__linux__) &&                                                   \
    (defined(FICLONE) ||                                                      \
     (defined(__GLIBC__) &&                                                   \
      (__GLIBC__ > 2 || (__GLIBC__ == 2 && __GLIBC_MINOR__ >= 27))))
  const std::string src_path(cpp11::safe[Rf_translateChar](from_r));
  const std::string dst_path(cpp11::safe[Rf_translateChar](to_r));
  int src_fd = open(src_path.c_str(), O_RDONLY | O_NOFOLLOW | O_CLOEXEC);
  if (src_fd < 0) return false;

  struct stat st;
  if (fstat(src_fd, &st) != 0 || !S_ISREG(st.st_mode)) {
    close(src_fd);
    return false;
  }

  const mode_t mode = st.st_mode & 0777;
  int dst_fd =
      open(dst_path.c_str(), O_WRONLY | O_CREAT | O_EXCL | O_CLOEXEC, mode);
  if (dst_fd < 0) {
    close(src_fd);
    return false;
  }

  bool copied = false;
#ifdef FICLONE
  if (ioctl(dst_fd, FICLONE, src_fd) == 0) {
    copied = true;
  }
#endif

#if defined(__GLIBC__) && \
    (__GLIBC__ > 2 || (__GLIBC__ == 2 && __GLIBC_MINOR__ >= 27))
  if (!copied) {
    bool ok = true;
    off_t total = 0;
    const size_t max_chunk = static_cast<size_t>(1) << 30;
    for (;;) {
      ssize_t n =
          copy_file_range(src_fd, nullptr, dst_fd, nullptr, max_chunk, 0);
      if (n == 0) break;
      if (n < 0) {
        if (errno == EINTR) continue;
        ok = false;
        break;
      }
      total += n;
    }
    // Some kernels and filesystems return 0 early without an error. Only a
    // complete copy counts; otherwise R falls back to an ordinary copy.
    copied = ok && total == st.st_size;
  }
#endif

  if (!copied) {
    close(dst_fd);
    close(src_fd);
    unlink(dst_path.c_str());
    return false;
  }

  (void)fchmod(dst_fd, mode);
  struct timespec times[2] = {st.st_atim, st.st_mtim};
  (void)futimens(dst_fd, times);

  int close_res = close(dst_fd);
  close(src_fd);
  if (close_res != 0) {
    unlink(dst_path.c_str());
    return false;
  }
  return true;
#else
  (void)from_r;
  (void)to_r;
  return false;
#endif
}
