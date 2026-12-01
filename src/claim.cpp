#include <cpp11.hpp>
#include <cerrno>
#include <cstring>
#include <string>

#ifdef _WIN32
#include <fcntl.h>
#include <io.h>
#include <sys/stat.h>
#include <windows.h>
#else
#include <fcntl.h>
#include <unistd.h>
#endif

// Create `path` only if it does not exist and write `contents` to it.
// Returns TRUE when this call created the file and FALSE when it already
// existed. The check and creation are one atomic operating-system call
// (O_CREAT | O_EXCL), which base R cannot do. projr and projcli both use this
// to claim `.projr/build.lock`.
[[cpp11::register]]
bool claim_file_create(cpp11::strings paths, cpp11::strings contents) {
  if (paths.size() != 1 || contents.size() != 1) cpp11::stop("Expected one path and one value.");
  const cpp11::r_string path = paths[0];
  const std::string bytes = contents[0];
#ifdef _WIN32
  const std::string utf8 = path;
  int size = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, utf8.c_str(), -1, nullptr, 0);
  if (!size) cpp11::stop("Invalid claim path.");
  std::wstring wide(size, L'\0');
  if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, utf8.c_str(), -1, &wide[0], size))
    cpp11::stop("Invalid claim path.");
  int fd = _wopen(wide.c_str(), _O_WRONLY | _O_CREAT | _O_EXCL | _O_BINARY, _S_IREAD | _S_IWRITE);
#else
  int fd = open(cpp11::safe[Rf_translateChar](path), O_WRONLY | O_CREAT | O_EXCL, 0644);
#endif
  if (fd < 0) {
    if (errno == EEXIST) return false;
    cpp11::stop("Cannot create %s: %s", std::string(path).c_str(), std::strerror(errno));
  }
  size_t written = 0;
  while (written < bytes.size()) {
#ifdef _WIN32
    int n = _write(fd, bytes.data() + written, static_cast<unsigned int>(bytes.size() - written));
#else
    ssize_t n = write(fd, bytes.data() + written, bytes.size() - written);
#endif
    if (n <= 0) {
      int error = errno;
#ifdef _WIN32
      _close(fd);
#else
      close(fd);
#endif
      // The claim exists but is incomplete; the caller removes it.
      cpp11::stop("Cannot write %s: %s", std::string(path).c_str(), std::strerror(error));
    }
    written += static_cast<size_t>(n);
  }
#ifdef _WIN32
  _close(fd);
#else
  close(fd);
#endif
  return true;
}
