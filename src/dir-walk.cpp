#include <cpp11.hpp>
#include <cerrno>
#include <string>
#include <unordered_set>
#include <utility>
#include <vector>

#ifdef _WIN32
#include <windows.h>
// Rtools40 (R 4.1) headers target pre-Vista Windows and omit this flag.
#ifndef WC_ERR_INVALID_CHARS
#define WC_ERR_INVALID_CHARS 0x00000080
#endif
#else
#include <dirent.h>
#include <limits.h>
#include <unistd.h>
#include <sys/stat.h>
#include <sys/types.h>
#endif

// Unix path limits count bytes, including the terminating null. Windows
// uses a separate character and registry check in .path_assert_length().
[[cpp11::register]]
double path_byte_limit_cpp() {
#ifndef _WIN32
#ifdef PATH_MAX
  return PATH_MAX;
#else
  const long limit = pathconf("/", _PC_PATH_MAX);
  if (limit > 0) return static_cast<double>(limit);
#endif
#endif
  return R_PosInf;
}

// One-pass recursive listing for .hash_dir_files(). It returns relative file
// and directory paths with `/` separators, unsorted, and a fallback flag. The
// flag is raised for anything the R walker must judge itself: a link or
// reparse point, a special file, a name that is not valid UTF-8 (or not ASCII
// outside a UTF-8 locale), a backslash in a Unix name, or any listing error.
// Entries whose relative path equals one of `prune` are skipped before their
// type is examined, as the R walker filters names before checking types; R
// passes only literal exclusions, so this never drops a path R would keep.

namespace {

bool valid_utf8(const std::string& text, bool allow_non_ascii) {
  const unsigned char* s = reinterpret_cast<const unsigned char*>(text.data());
  size_t n = text.size(), i = 0;
  while (i < n) {
    unsigned char c = s[i];
    if (c < 0x80) {
      ++i;
      continue;
    }
    if (!allow_non_ascii) return false;
    size_t len;
    unsigned int cp;
    if (c >= 0xC2 && c <= 0xDF) {
      len = 2;
      cp = c & 0x1F;
    } else if (c >= 0xE0 && c <= 0xEF) {
      len = 3;
      cp = c & 0x0F;
    } else if (c >= 0xF0 && c <= 0xF4) {
      len = 4;
      cp = c & 0x07;
    } else {
      return false;
    }
    if (i + len > n) return false;
    for (size_t k = 1; k < len; ++k) {
      if ((s[i + k] & 0xC0) != 0x80) return false;
      cp = (cp << 6) | (s[i + k] & 0x3F);
    }
    if ((len == 3 && cp < 0x800) || (len == 4 && cp < 0x10000) ||
        cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF)) {
      return false;
    }
    i += len;
  }
  return true;
}

struct Walk {
  std::vector<std::string> files;
  std::vector<std::string> dirs;
  std::unordered_set<std::string> prune;
  bool fallback = false;
};

#ifdef _WIN32

bool to_wide(const std::string& utf8, std::wstring& out) {
  int size = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, utf8.c_str(), -1, nullptr, 0);
  if (!size) return false;
  std::wstring wide(size, L'\0');
  if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, utf8.c_str(), -1, &wide[0], size))
    return false;
  wide.resize(size - 1);
  out.swap(wide);
  return true;
}

bool to_utf8(const wchar_t* wide, std::string& out) {
  int size = WideCharToMultiByte(CP_UTF8, WC_ERR_INVALID_CHARS, wide, -1, nullptr, 0, nullptr, nullptr);
  if (!size) return false;
  std::string utf8(size, '\0');
  if (!WideCharToMultiByte(CP_UTF8, WC_ERR_INVALID_CHARS, wide, -1, &utf8[0], size, nullptr, nullptr))
    return false;
  utf8.resize(size - 1);
  out.swap(utf8);
  return true;
}

void walk_all(const std::string& root, Walk& walk) {
  std::wstring wroot;
  if (!to_wide(root, wroot)) {
    walk.fallback = true;
    return;
  }
  std::vector<std::pair<std::wstring, std::string>> stack;
  stack.emplace_back(wroot, std::string());
  while (!stack.empty() && !walk.fallback) {
    std::pair<std::wstring, std::string> current = std::move(stack.back());
    stack.pop_back();
    std::wstring pattern = current.first;
    if (!pattern.empty() && pattern.back() != L'\\' && pattern.back() != L'/') pattern += L'\\';
    const std::wstring base = pattern;
    pattern += L'*';
    WIN32_FIND_DATAW data;
    HANDLE handle = FindFirstFileW(pattern.c_str(), &data);
    if (handle == INVALID_HANDLE_VALUE) {
      walk.fallback = true;
      return;
    }
    do {
      const wchar_t* name = data.cFileName;
      if ((name[0] == L'.' && name[1] == L'\0') ||
          (name[0] == L'.' && name[1] == L'.' && name[2] == L'\0')) {
        continue;
      }
      std::string utf8;
      if (!to_utf8(name, utf8)) {
        walk.fallback = true;
        break;
      }
      std::string rel = current.second.empty() ? utf8 : current.second + "/" + utf8;
      if (walk.prune.count(rel)) continue;
      DWORD attributes = data.dwFileAttributes;
      if (attributes & FILE_ATTRIBUTE_REPARSE_POINT) {
        walk.fallback = true;
        break;
      }
      if (attributes & FILE_ATTRIBUTE_DIRECTORY) {
        walk.dirs.push_back(rel);
        stack.emplace_back(base + name, std::move(rel));
      } else if (attributes & FILE_ATTRIBUTE_DEVICE) {
        walk.fallback = true;
        break;
      } else {
        walk.files.push_back(std::move(rel));
      }
    } while (FindNextFileW(handle, &data));
    DWORD error = GetLastError();
    FindClose(handle);
    if (!walk.fallback && error != ERROR_NO_MORE_FILES) walk.fallback = true;
  }
}

#else

enum class Kind { File, Directory, Other };

Kind lstat_kind(const std::string& path) {
  struct stat info;
  if (lstat(path.c_str(), &info) != 0) return Kind::Other;
  if (S_ISREG(info.st_mode)) return Kind::File;
  if (S_ISDIR(info.st_mode)) return Kind::Directory;
  return Kind::Other;
}

void walk_all(const std::string& root, bool utf8_locale, Walk& walk) {
  std::vector<std::pair<std::string, std::string>> stack;
  stack.emplace_back(root, std::string());
  while (!stack.empty() && !walk.fallback) {
    std::pair<std::string, std::string> current = std::move(stack.back());
    stack.pop_back();
    DIR* dir = opendir(current.first.c_str());
    if (dir == nullptr) {
      walk.fallback = true;
      return;
    }
    const std::string base =
      (!current.first.empty() && current.first.back() == '/') ? current.first : current.first + "/";
    struct dirent* entry;
    // readdir() returns NULL both at the end and on error; errno tells them apart.
    for (errno = 0; (entry = readdir(dir)) != nullptr; errno = 0) {
      const char* name = entry->d_name;
      if ((name[0] == '.' && name[1] == '\0') ||
          (name[0] == '.' && name[1] == '.' && name[2] == '\0')) {
        continue;
      }
      std::string leaf(name);
      if (leaf.find('\\') != std::string::npos || !valid_utf8(leaf, utf8_locale)) {
        walk.fallback = true;
        break;
      }
      std::string rel = current.second.empty() ? leaf : current.second + "/" + leaf;
      if (walk.prune.count(rel)) continue;
      Kind kind;
#ifdef DT_UNKNOWN
      switch (entry->d_type) {
        case DT_REG: kind = Kind::File; break;
        case DT_DIR: kind = Kind::Directory; break;
        case DT_UNKNOWN: kind = lstat_kind(base + leaf); break;
        default: kind = Kind::Other; break;
      }
#else
      kind = lstat_kind(base + leaf);
#endif
      if (kind == Kind::Other) {
        walk.fallback = true;
        break;
      }
      if (kind == Kind::Directory) {
        walk.dirs.push_back(rel);
        stack.emplace_back(base + leaf, std::move(rel));
      } else {
        walk.files.push_back(std::move(rel));
      }
    }
    if (!walk.fallback && errno != 0) walk.fallback = true;
    closedir(dir);
  }
}

#endif

}  // namespace

[[cpp11::register]]
cpp11::list dir_walk_cpp(cpp11::strings root, cpp11::strings prune, bool utf8_locale) {
  if (root.size() != 1) cpp11::stop("Expected one directory.");
  Walk walk;
  for (R_xlen_t i = 0; i < prune.size(); ++i) {
    if (prune[i] == NA_STRING) continue;
    walk.prune.insert(std::string(prune[i]));
  }
#ifdef _WIN32
  (void) utf8_locale;
  walk_all(std::string(root[0]), walk);
#else
  walk_all(std::string(cpp11::safe[Rf_translateChar](root[0])), utf8_locale, walk);
#endif
  if (walk.fallback) {
    walk.files.clear();
    walk.dirs.clear();
  }
  cpp11::writable::strings files(static_cast<R_xlen_t>(walk.files.size()));
  for (size_t i = 0; i < walk.files.size(); ++i) files[i] = walk.files[i];
  cpp11::writable::strings dirs(static_cast<R_xlen_t>(walk.dirs.size()));
  for (size_t i = 0; i < walk.dirs.size(); ++i) dirs[i] = walk.dirs[i];
  using namespace cpp11::literals;
  return cpp11::writable::list({
    "files"_nm = files,
    "dirs"_nm = dirs,
    "fallback"_nm = cpp11::as_sexp(walk.fallback)
  });
}
