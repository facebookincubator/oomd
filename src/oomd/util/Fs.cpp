/*
 * Copyright (C) 2018-present, Facebook, Inc.
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; version 2 of the License.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along
 * with this program; if not, write to the Free Software Foundation, Inc.,
 * 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.
 */

#include <array>
#include <optional>

#include "oomd/util/Fs.h"

#include <dirent.h>
#include <fcntl.h>
#include <glob.h>
#include <linux/limits.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/xattr.h>
#include <unistd.h>

#include <charconv>
#include <cinttypes>
#include <fstream>
#include <string_view>
#include <utility>

#include "oomd/util/ScopeGuard.h"
#include "oomd/util/Util.h"

namespace {

enum class PsiFormat {
  MISSING = 0, // File is missing
  INVALID, // Don't recognize
  EXPERIMENTAL, // Experimental format
  UPSTREAM, // Upstream kernel format
};

PsiFormat getPsiFormat(const std::vector<std::string>& lines) {
  if (lines.size() == 0) {
    return PsiFormat::MISSING;
  }

  const auto& first = lines[0];
  if (Oomd::Util::startsWith("some", first) && lines.size() >= 2) {
    return PsiFormat::UPSTREAM;
  } else if (Oomd::Util::startsWith("aggr", first) && lines.size() >= 3) {
    return PsiFormat::EXPERIMENTAL;
  } else {
    return PsiFormat::INVALID;
  }
}

} // namespace

namespace Oomd {

SystemMaybe<Fs::Fd>
Fs::Fd::openat(const DirFd& dirfd, const std::string& path, bool read_only) {
  int flags = read_only ? O_RDONLY : O_WRONLY;
  const auto fd = ::openat(dirfd.fd(), path.c_str(), flags);
  if (fd == -1) {
    return SYSTEM_ERROR(errno);
  }
  return Fd(fd);
}

SystemMaybe<Fs::Fd> Fs::Fd::open(const std::string& path, bool read_only) {
  int flags = read_only ? O_RDONLY : O_WRONLY;
  const auto fd = ::open(path.c_str(), flags);
  if (fd == -1) {
    return SYSTEM_ERROR(errno);
  }
  return Fd(fd);
}

SystemMaybe<uint64_t> Fs::Fd::inode() const {
  struct ::stat buf;
  if (::fstat(fd_, &buf) == 0) {
    return static_cast<uint64_t>(buf.st_ino);
  }
  return SYSTEM_ERROR(errno);
}

void Fs::Fd::close() {
  if (fd_ != -1) {
    ::close(fd_);
    fd_ = -1;
  }
}

SystemMaybe<Fs::DirFd> Fs::DirFd::open(const std::string& path) {
  int fd = ::open(path.c_str(), O_RDONLY | O_DIRECTORY);
  if (fd == -1) {
    return SYSTEM_ERROR(errno);
  }
  return DirFd(fd);
}

SystemMaybe<Fs::DirFd> Fs::DirFd::openChildDir(const std::string& path) const {
  int child_fd = ::openat(fd(), path.c_str(), O_RDONLY | O_DIRECTORY);
  if (child_fd == -1) {
    return SYSTEM_ERROR(errno);
  }
  return DirFd(child_fd);
}

bool Fs::isCgroupValid(const DirFd& dirfd) {
  // If cgroup.controllers file exists, the cgroup should still be valid
  return ::faccessat(dirfd.fd(), kControllersFile, F_OK, 0) == 0;
}

SystemMaybe<Fs::DirEnts>
Fs::readDirFromDIR(DIR* d, int flags, ReaddirFn reader, void* context) {
  Fs::DirEnts de;

  while (true) {
    errno = 0;
    struct dirent* dir = reader(d, context);
    if (dir == nullptr) {
      if (errno != 0) {
        return SYSTEM_ERROR(errno);
      }
      break;
    }

    const std::string_view name{dir->d_name};
    if (name == "." || name == "..") {
      continue;
    }

    /*
     * Optimisation: Avoid doing lstat calls if kernfs gives us back d_type.
     * This actually can be pretty useful, since avoiding lstat()ing everything
     * can reduce oomd CPU usage by ~10% on a reasonably sized cgroup
     * hierarchy.
     */
    if ((flags & DirEntFlags::DE_FILE) && dir->d_type == DT_REG) {
      de.files.emplace_back(dir->d_name);
      continue;
    }
    if ((flags & DirEntFlags::DE_DIR) && dir->d_type == DT_DIR) {
      de.dirs.emplace_back(dir->d_name);
      continue;
    }

    struct stat buf;
    int ret = ::fstatat(dirfd(d), dir->d_name, &buf, AT_SYMLINK_NOFOLLOW);
    if (ret == -1) {
      return SYSTEM_ERROR(errno);
    }

    if ((flags & DirEntFlags::DE_FILE) && S_ISREG(buf.st_mode)) {
      de.files.emplace_back(dir->d_name);
    }
    if ((flags & DirEntFlags::DE_DIR) && S_ISDIR(buf.st_mode)) {
      de.dirs.emplace_back(dir->d_name);
    }
  }

  return de;
}

SystemMaybe<Fs::DirEnts> Fs::readDirAt(const DirFd& dirfd, int flags) {
  return readDirAtWithReader(
      dirfd,
      flags,
      [](DIR* dir, void*) -> struct dirent* { return ::readdir(dir); },
      nullptr);
}

SystemMaybe<Fs::DirEnts> Fs::readDirAtWithReader(
    const DirFd& dirfd,
    int flags,
    ReaddirFn reader,
    void* context) {
  // once an fd is passed to fdopendir, it is unusable except through that DIR
  int fresh_fd = ::dup(dirfd.fd());

  DIR* d = ::fdopendir(fresh_fd);
  if (!d) {
    auto e = errno;
    ::close(fresh_fd);
    return SYSTEM_ERROR(e);
  }

  // even though we dup()ed dirfd.fd(), the copied fd shares state with
  // dirfd.fd(). For dirfd to be reusable again, we need to rewind it, which
  // we can do through d.
  // rewinddir causes DIR to refer to the current state of the directory.
  // Therefore call it right before readdir to ensure seeing new entries.
  ::rewinddir(d);

  OOMD_SCOPE_EXIT {
    ::closedir(d);
  };

  return Fs::readDirFromDIR(d, flags, reader, context);
}

SystemMaybe<Fs::DirEnts> Fs::readDir(const std::string& path, int flags) {
  DIR* d = ::opendir(path.c_str());
  if (!d) {
    return SYSTEM_ERROR(errno);
  }
  OOMD_SCOPE_EXIT {
    ::closedir(d);
  };
  return readDirFromDIR(
      d, flags, [](DIR* dir, void*) { return ::readdir(dir); }, nullptr);
}

bool Fs::isDir(const std::string& path) {
  struct stat sb;
  if (!::stat(path.c_str(), &sb) && S_ISDIR(sb.st_mode)) {
    return true;
  }

  return false;
}

SystemMaybe<std::vector<std::string>> Fs::glob(
    const std::string& pattern,
    bool dir_only) {
  glob_t globbuf;
  std::vector<std::string> ret;
  int flags = GLOB_NOSORT | GLOB_BRACE | GLOB_ERR;
  if (dir_only) {
    flags |= GLOB_ONLYDIR;
  }
  auto ec = ::glob(pattern.c_str(), flags, nullptr, &globbuf);
  OOMD_SCOPE_EXIT {
    ::globfree(&globbuf);
  };
  if (!ec) {
    for (size_t i = 0; i < globbuf.gl_pathc; i++) {
      std::string path(globbuf.gl_pathv[i]);
      // GLOB_ONLYDIR is a hint and we need to double check
      if (dir_only && !isDir(path)) {
        continue;
      }
      ret.emplace_back(std::move(path));
    }
    return ret;
  } else if (ec == GLOB_NOMATCH) {
    // Error with GLOB_NOMATCH just means nothing matched, return empty vec
    return ret;
  } else if (ec == GLOB_NOSPACE) {
    return SYSTEM_ERROR(ENOMEM);
  } else if (ec == GLOB_ABORTED) {
    return SYSTEM_ERROR(EINVAL);
  } else {
    // Shouldn't be possible, ENOSYS seems reasonable
    return SYSTEM_ERROR(ENOSYS);
  }
}

void Fs::removePrefix(std::string& str, const std::string& prefix) {
  if (str.find(prefix) != std::string::npos) {
    // Strip the leading './' if it exists and we haven't been explicitly
    // told to strip it
    if (str.find("./") == 0 && prefix.find("./") != 0) {
      str.erase(0, 2);
    }

    str.erase(0, prefix.size());
  }
}

/* Reads a file and returns a newline separated vector of strings */
SystemMaybe<std::vector<std::string>> Fs::readFileByLine(
    const std::string& path,
    const char delim) {
  std::ifstream f(path, std::ios::in);
  if (!f.is_open()) {
    return SYSTEM_ERROR(ENOENT);
  }

  std::string s;
  std::vector<std::string> v;
  while (std::getline(f, s, f.widen(delim))) {
    v.push_back(std::move(s));
  }

  // Error when reading file, and thus content might be corrupted
  if (f.bad()) {
    return SYSTEM_ERROR(EINVAL);
  }

  return v;
}

SystemMaybe<std::vector<std::string>> Fs::readFileByLine(Fd&& fd) {
  Fd file(std::move(fd));
  std::vector<std::string> lines;
  std::string partial;
  char buf[4096];
  while (true) {
    const auto n = ::read(file.fd(), buf, sizeof(buf));
    if (n < 0) {
      return SYSTEM_ERROR(errno);
    }
    if (n == 0) {
      break;
    }

    std::string_view chunk(buf, static_cast<size_t>(n));
    while (!chunk.empty()) {
      const auto end = chunk.find('\n');
      if (end == std::string_view::npos) {
        partial.append(chunk);
        break;
      }
      if (partial.empty()) {
        lines.emplace_back(chunk.substr(0, end));
      } else {
        partial.append(chunk.substr(0, end));
        lines.push_back(std::move(partial));
        partial.clear();
      }
      chunk.remove_prefix(end + 1);
    }
  }
  if (!partial.empty()) {
    // As with getline, an unterminated final line was read as a C string.
    lines.emplace_back(partial.c_str());
  }
  return lines;
}

SystemMaybe<Unit> Fs::checkExistAt(const DirFd& dirfd, const char* name) {
  if (int rc = ::faccessat(dirfd.fd(), name, F_OK, 0); rc == 0) {
    return noSystemError();
  } else {
    return SYSTEM_ERROR(rc);
  }
}

SystemMaybe<std::vector<std::string>> Fs::readControllersAt(
    const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kControllersFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  return Util::split((*lines)[0], ' ');
}

SystemMaybe<std::vector<int>> Fs::getPidsAt(const DirFd& dirfd) {
  auto str_pids = readFileByLine(Fs::Fd::openat(dirfd, kProcsFile));
  if (!str_pids) {
    return SYSTEM_ERROR(str_pids.error());
  }
  std::vector<int> pids;
  for (const auto& sp : *str_pids) {
    pids.push_back(std::stoi(sp));
  }
  return pids;
}

SystemMaybe<bool> Fs::readIsPopulatedAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kEventsFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  for (const auto& line : *lines) {
    std::vector<std::string> toks = Util::split(line, ' ');
    if (toks.size() == 2 && toks[0] == "populated") {
      if (toks[1] == "1") {
        return true;
      } else if (toks[1] == "0") {
        return false;
      } else {
        return SYSTEM_ERROR(EINVAL);
      }
    }
  }

  return SYSTEM_ERROR(EINVAL);
}

std::string Fs::pressureTypeToString(PressureType type) {
  switch (type) {
    case PressureType::SOME:
      return "some";
    case PressureType::FULL:
      return "full";
  }
  __builtin_unreachable();
}

SystemMaybe<ResourcePressure> Fs::readRespressureFromLines(
    const std::vector<std::string>& lines,
    PressureType type) {
  auto type_name = pressureTypeToString(type);
  size_t pressure_line_index = 0;
  switch (type) {
    case PressureType::SOME:
      pressure_line_index = 0;
      break;
    case PressureType::FULL:
      pressure_line_index = 1;
      break;
  }

  switch (getPsiFormat(lines)) {
    case PsiFormat::UPSTREAM: {
      // Upstream v4.16+ format
      //
      // some avg10=0.22 avg60=0.17 avg300=1.11 total=58761459
      // full avg10=0.22 avg60=0.16 avg300=1.08 total=58464525
      std::vector<std::string> toks =
          Util::split(lines[pressure_line_index], ' ');
      if (toks[0] != type_name) {
        return SYSTEM_ERROR(EINVAL);
      }
      std::vector<std::string> avg10 = Util::split(toks[1], '=');
      if (avg10[0] != "avg10") {
        return SYSTEM_ERROR(EINVAL);
      }
      std::vector<std::string> avg60 = Util::split(toks[2], '=');
      if (avg60[0] != "avg60") {
        return SYSTEM_ERROR(EINVAL);
      }
      std::vector<std::string> avg300 = Util::split(toks[3], '=');
      if (avg300[0] != "avg300") {
        return SYSTEM_ERROR(EINVAL);
      }
      std::vector<std::string> total = Util::split(toks[4], '=');
      if (total[0] != "total") {
        return SYSTEM_ERROR(EINVAL);
      }

      return ResourcePressure{
          std::stof(avg10[1]),
          std::stof(avg60[1]),
          std::stof(avg300[1]),
          std::chrono::microseconds(std::stoull(total[1])),
      };
    }
    case PsiFormat::EXPERIMENTAL: {
      // Old experimental format
      //
      // aggr 316016073
      // some 0.00 0.03 0.05
      // full 0.00 0.03 0.05
      std::vector<std::string> toks =
          Util::split(lines[pressure_line_index + 1], ' ');
      if (toks[0] != type_name) {
        return SYSTEM_ERROR(EINVAL);
      }

      return ResourcePressure{
          std::stof(toks[1]),
          std::stof(toks[2]),
          std::stof(toks[3]),
          std::nullopt,
      };
    }
    case PsiFormat::MISSING:
      // Missing the control file
      return SYSTEM_ERROR(ENOENT);
    case PsiFormat::INVALID:
      return SYSTEM_ERROR(EINVAL);
  }
  __builtin_unreachable();
}

SystemMaybe<int64_t> Fs::readRootMemcurrent() {
  auto meminfo = getMeminfo("/proc/meminfo");
  if (!meminfo) {
    return SYSTEM_ERROR(meminfo.error());
  }

  if (!meminfo->count("MemTotal") || !meminfo->count("MemFree")) {
    return SYSTEM_ERROR(EINVAL);
  }
  return (*meminfo)["MemTotal"] - (*meminfo)["MemFree"];
}

SystemMaybe<int64_t> Fs::readMemcurrentAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kMemCurrentFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  return static_cast<int64_t>(std::stoll((*lines)[0]));
}

SystemMaybe<ResourcePressure> Fs::readRootMempressure(PressureType type) {
  auto lines = readFileByLine("/proc/pressure/memory");
  if (!lines) {
    lines = readFileByLine("/proc/mempressure");
  }

  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  return readRespressureFromLines(*lines, type);
}

SystemMaybe<ResourcePressure> Fs::readMempressureAt(
    const DirFd& dirfd,
    PressureType type) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kMemPressureFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  return readRespressureFromLines(*lines, type);
}

SystemMaybe<int64_t> Fs::readMinMaxLowHighFromLines(
    const std::vector<std::string>& lines) {
  if (lines.size() != 1) {
    return SYSTEM_ERROR(EINVAL);
  }
  if (lines[0] == "max") {
    return std::numeric_limits<int64_t>::max();
  }
  return static_cast<int64_t>(std::stoll(lines[0]));
}

SystemMaybe<int64_t> Fs::readMemlowAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kMemLowFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  auto ret = Fs::readMinMaxLowHighFromLines(*lines);
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return ret;
}

SystemMaybe<int64_t> Fs::readMemhighAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kMemHighFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  auto ret = Fs::readMinMaxLowHighFromLines(*lines);
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return ret;
}

SystemMaybe<int64_t> Fs::readMemmaxAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kMemMaxFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  auto ret = Fs::readMinMaxLowHighFromLines(*lines);
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return ret;
}

SystemMaybe<int64_t> Fs::readMemhightmpFromLines(
    const std::vector<std::string>& lines) {
  if (lines.size() != 1) {
    return SYSTEM_ERROR(ENOENT);
  }
  auto tokens = Util::split(lines[0], ' ');
  if (tokens.size() != 2) {
    return SYSTEM_ERROR(EINVAL);
  }
  if (tokens[0] == "max") {
    return std::numeric_limits<int64_t>::max();
  }
  return static_cast<int64_t>(std::stoll(tokens[0]));
}

SystemMaybe<int64_t> Fs::readMemhightmpAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kMemHighTmpFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  auto ret = readMemhightmpFromLines(*lines);
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return ret;
}

SystemMaybe<int64_t> Fs::readMemminAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kMemMinFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  auto ret = Fs::readMinMaxLowHighFromLines(*lines);
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return ret;
}

SystemMaybe<int64_t> Fs::readSwapCurrentAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kMemSwapCurrentFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  // The swap controller can be disabled via CONFIG_MEMCG_SWAP=n
  return std::stoll((*lines)[0]);
}

SystemMaybe<int64_t> Fs::readSwapMaxAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kMemSwapMaxFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  auto ret = Fs::readMinMaxLowHighFromLines(*lines);
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return ret;
}

SystemMaybe<int64_t> Fs::readPidsCurrentAt(const DirFd& dirfd) {
  auto line = Fs::readFileByLine(Fs::Fd::openat(dirfd, Fs::kPidsCurr));
  if (!line) {
    return SYSTEM_ERROR(line.error());
  }
  return std::stoll((*line)[0]);
}

SystemMaybe<std::unordered_map<std::string, int64_t>> Fs::getVmstat(
    const std::string& path) {
  auto lines = readFileByLine(path);
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  std::unordered_map<std::string, int64_t> map;
  map.reserve((*lines).size());

  for (auto& line : *lines) {
    auto end_first = line.find(' ');
    if (end_first == std::string::npos) {
      return SYSTEM_ERROR(EINVAL, "Invalid vmstat line format: ", line);
    }

    auto begin_second = end_first + 1;
    auto key = line.substr(0, end_first);
    auto item = line.substr(begin_second, line.size() - begin_second);

    map[key] = static_cast<int64_t>(std::stoll(item));
  }

  return map;
}

SystemMaybe<std::unordered_map<std::string, int64_t>> Fs::getMeminfo(
    const std::string& path) {
  char name[256] = {0};
  uint64_t val;
  std::unordered_map<std::string, int64_t> map;

  auto lines = readFileByLine(path);
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  for (auto& line : *lines) {
    int ret =
        sscanf(line.c_str(), "%255[^:]:%*[ \t]%" SCNu64 "%*s\n", name, &val);
    if (ret == 2) {
      map[name] = val * 1024;
    }
  }

  return map;
}

namespace {
// Reads a cgroup file in full.
SystemMaybe<std::string> readStatFile(
    const Fs::DirFd& dirfd,
    const char* name) {
  auto fd = Fs::Fd::openat(dirfd, name);
  if (!fd) {
    return SYSTEM_ERROR(fd.error());
  }
  std::string buf;
  buf.reserve(4096);
  char chunk[4096];
  while (true) {
    ssize_t n = ::read(fd->fd(), chunk, sizeof(chunk));
    if (n > 0) {
      buf.append(chunk, static_cast<size_t>(n));
    } else if (n == 0) {
      break;
    } else if (errno == EINTR) {
      continue;
    } else {
      return SYSTEM_ERROR(errno);
    }
  }
  return buf;
}

// Calls fn(key, value) for each line of a flat-keyed cgroup file such as
// memory.stat or cgroup.stat. The kernel writes these as "<key> <value>" with
// one space and an unsigned decimal value; other lines are skipped.
template <typename Fn>
void forEachStatLine(std::string_view buf, Fn&& fn) {
  const char* p = buf.data();
  const char* const end = p + buf.size();
  while (p < end) {
    const char* line_end = static_cast<const char*>(::memchr(p, '\n', end - p));
    if (line_end == nullptr) {
      line_end = end;
    }
    const char* space =
        static_cast<const char*>(::memchr(p, ' ', line_end - p));
    if (space != nullptr) {
      uint64_t val = 0;
      if (std::from_chars(space + 1, line_end, val).ec == std::errc()) {
        fn(std::string_view(p, space - p), static_cast<int64_t>(val));
      }
    }
    p = line_end == end ? end : line_end + 1;
  }
}

constexpr std::pair<std::string_view, std::optional<int64_t> MemoryStat::*>
    kMemoryStatFields[] = {
        {"anon", &MemoryStat::anon},
        {"file", &MemoryStat::file},
        {"shmem", &MemoryStat::shmem},
        {"zswap", &MemoryStat::zswap},
        {"swapcached", &MemoryStat::swapcached},
        {"active_anon", &MemoryStat::active_anon},
        {"inactive_anon", &MemoryStat::inactive_anon},
        {"active_file", &MemoryStat::active_file},
        {"inactive_file", &MemoryStat::inactive_file},
        {"pgscan", &MemoryStat::pgscan},
};
} // namespace

SystemMaybe<MemoryStat> Fs::getMemstatAt(const DirFd& dirfd) {
  auto buf = readStatFile(dirfd, kMemStatFile);
  if (!buf) {
    return SYSTEM_ERROR(buf.error());
  }

  MemoryStat stat;
  forEachStatLine(*buf, [&](std::string_view key, int64_t val) {
    for (const auto& [name, field] : kMemoryStatFields) {
      if (key == name) {
        stat.*field = val;
        break;
      }
    }
  });
  return stat;
}

SystemMaybe<ResourcePressure> Fs::readRootIopressure(PressureType type) {
  auto lines = readFileByLine("/proc/pressure/io");
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  return readRespressureFromLines(*lines, type);
}

SystemMaybe<ResourcePressure> Fs::readIopressureAt(
    const DirFd& dirfd,
    PressureType type) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kIoPressureFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  return readRespressureFromLines(*lines, type);
}

SystemMaybe<IOStat> Fs::readIostatAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kIoStatFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }

  std::vector<DeviceIOStat> io_stat;
  io_stat.reserve(lines->size());

  for (const auto& line : *lines) {
    // format
    //
    // 0:0 rbytes=0 wbytes=0 rios=0 wios=0 dbytes=0 dios=0
    DeviceIOStat dev_io_stat;
    int major, minor;
    int ret = sscanf(
        line.c_str(),
        "%d:%d rbytes=%" SCNd64 " wbytes=%" SCNd64 " rios=%" SCNd64
        " wios=%" SCNd64 " dbytes=%" SCNd64 " dios=%" SCNd64 "\n",
        &major,
        &minor,
        &dev_io_stat.rbytes,
        &dev_io_stat.wbytes,
        &dev_io_stat.rios,
        &dev_io_stat.wios,
        &dev_io_stat.dbytes,
        &dev_io_stat.dios);

    if (ret != 8) {
      return SYSTEM_ERROR(EINVAL);
    }
    dev_io_stat.dev_id = std::to_string(major) + ":" + std::to_string(minor);
    io_stat.push_back(dev_io_stat);
  }
  return io_stat;
}

SystemMaybe<Unit> Fs::writeControlFileAt(
    SystemMaybe<Fd>&& fd,
    const std::string& content) {
  if (!fd) {
    return SYSTEM_ERROR(fd.error());
  }
  auto ret = Util::writeFull(fd->fd(), content.c_str(), content.size());
  if (ret < 0) {
    return SYSTEM_ERROR(errno);
  }

  return noSystemError();
}

SystemMaybe<Unit> Fs::writeMemhighAt(const DirFd& dirfd, int64_t value) {
  auto val_str = std::to_string(value);
  auto ret =
      writeControlFileAt(Fs::Fd::openat(dirfd, kMemHighFile, false), val_str);
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return noSystemError();
}

SystemMaybe<Unit> Fs::writeMemhightmpAt(
    const DirFd& dirfd,
    int64_t value,
    std::chrono::microseconds duration) {
  auto val_str = std::to_string(value) + " " + std::to_string(duration.count());
  auto ret = writeControlFileAt(
      Fs::Fd::openat(dirfd, kMemHighTmpFile, false), val_str);
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return noSystemError();
}

SystemMaybe<Unit> Fs::writeMemReclaimAt(
    const DirFd& dirfd,
    int64_t value,
    std::optional<int64_t> swappiness) {
  auto val_str = std::to_string(value);
  if (swappiness) {
    val_str += " swappiness=" + std::to_string(*swappiness);
  }
  auto ret = writeControlFileAt(
      Fs::Fd::openat(dirfd, kMemReclaimFile, false), val_str);
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return noSystemError();
}

SystemMaybe<Unit> Fs::writeFreezeAt(const DirFd& dirfd, int freeze) {
  auto val_str = std::to_string(freeze);
  auto ret =
      writeControlFileAt(Fs::Fd::openat(dirfd, kCgroupFreeze, false), val_str);
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return noSystemError();
}

SystemMaybe<Unit> Fs::writeKillAt(const DirFd& dirfd) {
  auto ret = writeControlFileAt(Fs::Fd::openat(dirfd, kCgroupKill, false), "1");
  if (!ret) {
    return SYSTEM_ERROR(ret.error());
  }
  return noSystemError();
}

SystemMaybe<int64_t> Fs::getNrDyingDescendantsAt(const DirFd& dirfd) {
  auto buf = readStatFile(dirfd, kCgroupStatFile);
  if (!buf) {
    return SYSTEM_ERROR(buf.error());
  }
  // Will return 0 for missing entries
  int64_t nr_dying_descendants = 0;
  forEachStatLine(*buf, [&](std::string_view key, int64_t val) {
    if (key == "nr_dying_descendants") {
      nr_dying_descendants = val;
    }
  });
  return nr_dying_descendants;
}

SystemMaybe<KillPreference> Fs::readKillPreferenceAt(const DirFd& path) {
  auto maybe = Fs::hasxattrAt(path, kOomdSystemPreferXAttr);
  if (!maybe) {
    return SYSTEM_ERROR(maybe.error());
  }

  if (*maybe) {
    return KillPreference::PREFER;
  }

  maybe = Fs::hasxattrAt(path, kOomdUserPreferXAttr);
  if (!maybe) {
    return SYSTEM_ERROR(maybe.error());
  }

  if (*maybe) {
    return KillPreference::PREFER;
  }

  maybe = Fs::hasxattrAt(path, kOomdSystemAvoidXAttr);
  if (!maybe) {
    return SYSTEM_ERROR(maybe.error());
  }

  if (*maybe) {
    return KillPreference::AVOID;
  }

  maybe = Fs::hasxattrAt(path, kOomdUserAvoidXAttr);
  if (!maybe) {
    return SYSTEM_ERROR(maybe.error());
  }

  if (*maybe) {
    return KillPreference::AVOID;
  }

  return KillPreference::NORMAL;
}

SystemMaybe<bool> Fs::readMemoryOomGroupAt(const DirFd& dirfd) {
  auto lines = readFileByLine(Fs::Fd::openat(dirfd, kMemOomGroupFile));
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  return *lines == std::vector<std::string>({"1"});
}

SystemMaybe<Unit> Fs::setxattr(
    const std::string& path,
    const std::string& attr,
    const std::string& val) {
  int ret = ::setxattr(path.c_str(), attr.c_str(), val.c_str(), val.size(), 0);
  if (ret == -1) {
    return SYSTEM_ERROR(errno);
  }
  return noSystemError();
}

SystemMaybe<std::string> Fs::getxattr(
    const std::string& path,
    const std::string& attr) {
  std::string val;

  int size = ::getxattr(path.c_str(), attr.c_str(), nullptr, 0);
  if (size == -1) {
    if (errno == ENODATA) {
      return val;
    }
    return SYSTEM_ERROR(errno);
  }

  val.resize(size);
  size = ::getxattr(path.c_str(), attr.c_str(), &val[0], val.size());
  if (size == -1) {
    // We checked above but this could have raced, so check again
    if (errno == ENODATA) {
      return std::string{};
    }
    return SYSTEM_ERROR(errno);
  }
  return val;
}

SystemMaybe<std::optional<std::string>> Fs::getxattrAt(
    const DirFd& dirfd,
    const std::string& attr) {
  // Do not zero-initialize this 64 KiB buffer.
  // fgetxattr() writes every byte that this function reads.
  // NOLINTNEXTLINE(cppcoreguidelines-pro-type-member-init)
  std::array<char, XATTR_SIZE_MAX> value;
  auto size = ::fgetxattr(dirfd.fd(), attr.c_str(), value.data(), value.size());
  if (size == -1) {
    if (errno == ENODATA) {
      return std::optional<std::string>{std::nullopt};
    }
    return SYSTEM_ERROR(errno);
  }

  return std::optional<std::string>{
      std::string(value.data(), static_cast<size_t>(size))};
}

SystemMaybe<bool> Fs::hasxattrAt(const DirFd& dirfd, const std::string& attr) {
  auto ret = ::fgetxattr(dirfd.fd(), attr.c_str(), nullptr, 0);
  if (ret == -1) {
    if (errno == ENODATA || errno == EOPNOTSUPP) {
      return false;
    }
    return SYSTEM_ERROR(errno);
  }
  return true;
}

bool Fs::isUnderParentPath(
    const std::string& parent_path,
    const std::string& path) {
  if (parent_path.empty() || path.empty()) {
    return false;
  }

  auto parent_parts = Util::split(parent_path, '/');
  auto path_parts = Util::split(path, '/');
  int i = 0;

  if (path_parts.size() < parent_parts.size()) {
    return false;
  }

  for (const auto& parts : parent_parts) {
    if (path_parts[i] != parts) {
      return false;
    }
    i++;
  }
  return true;
}

SystemMaybe<std::string> Fs::getCgroup2MountPoint(const std::string& path) {
  auto lines = readFileByLine(path);
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  for (auto& line : *lines) {
    auto parts = Util::split(line, ' ');
    if (parts.size() > 2) {
      if (parts[2] == "cgroup2") {
        return parts[1] + '/';
      }
    }
  }
  return SYSTEM_ERROR(EINVAL, path);
}

SystemMaybe<DeviceType> Fs::getDeviceType(
    const std::string& dev_id,
    const std::string& path) {
  const auto deviceTypeFile =
      path + "/" + dev_id + "/" + kDeviceTypeDir + "/" + kDeviceTypeFile;
  auto lines = readFileByLine(deviceTypeFile);
  if (!lines) {
    return SYSTEM_ERROR(lines.error());
  }
  if (lines->size() == 1) {
    if ((*lines)[0] == "1") {
      return DeviceType::HDD;
    } else if ((*lines)[0] == "0") {
      return DeviceType::SSD;
    }
  }
  return SYSTEM_ERROR(EINVAL, deviceTypeFile);
}

SystemMaybe<int> Fs::getSwappiness(const std::string& path) {
  auto str_swappiness = readFileByLine(Fd::open(path));
  if (!str_swappiness) {
    return SYSTEM_ERROR(str_swappiness.error());
  }
  if (str_swappiness->size() != 1) {
    return SYSTEM_ERROR(EINVAL, path, " malformed");
  }
  return std::stoi((*str_swappiness)[0]);
}

SystemMaybe<Unit> Fs::setSwappiness(int swappiness, const std::string& path) {
  return writeControlFileAt(Fd::open(path, false), std::to_string(swappiness));
}

} // namespace Oomd
