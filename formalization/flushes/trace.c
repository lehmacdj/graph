// Writes down what a program does to files, in order: loaded with
// DYLD_INSERT_LIBRARIES, with the file for the trace in FLUSH_TRACE. Each line
// is a kind, then paths, separated by tabs.
#include <copyfile.h>
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/param.h>
#include <sys/stat.h>
#include <sys/uio.h>
#include <unistd.h>

#define REPLACE(new, old)                                             \
  __attribute__((used, section("__DATA,__interpose"))) static struct { \
    const void *a, *b;                                                \
  } swap_##old = {(const void *)new, (const void *)old}

static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static int trace = -1;

static void say(const char *kind, const char *one, const char *two) {
  int kept = errno;
  char line[3 * MAXPATHLEN];
  int n = snprintf(line, sizeof line, "%s\t%s\t%s\n", kind, one, two);
  pthread_mutex_lock(&lock);
  if (trace < 0 && getenv("FLUSH_TRACE"))
    trace = open(getenv("FLUSH_TRACE"), O_WRONLY | O_APPEND | O_CREAT | O_CLOEXEC, 0600);
  if (trace >= 0) write(trace, line, n);
  pthread_mutex_unlock(&lock);
  errno = kept;
}

static void say_fd(const char *kind, int fd) {
  int kept = errno;
  struct stat s;
  char path[MAXPATHLEN];
  if (fstat(fd, &s) == 0 && (S_ISREG(s.st_mode) || S_ISDIR(s.st_mode)) &&
      fcntl(fd, F_GETPATH, path) == 0)
    say(kind, path, "");
  errno = kept;
}

static void say_path(const char *kind, const char *path) {
  int kept = errno;
  char full[MAXPATHLEN];
  if (realpath(path, full)) say(kind, full, "");
  errno = kept;
}

static ssize_t my_write(int fd, const void *b, size_t n) {
  ssize_t r = write(fd, b, n);
  if (r > 0) say_fd("write", fd);
  return r;
}
REPLACE(my_write, write);

static ssize_t my_pwrite(int fd, const void *b, size_t n, off_t o) {
  ssize_t r = pwrite(fd, b, n, o);
  if (r > 0) say_fd("write", fd);
  return r;
}
REPLACE(my_pwrite, pwrite);

static ssize_t my_writev(int fd, const struct iovec *v, int n) {
  ssize_t r = writev(fd, v, n);
  if (r > 0) say_fd("write", fd);
  return r;
}
REPLACE(my_writev, writev);

static int my_ftruncate(int fd, off_t n) {
  int r = ftruncate(fd, n);
  if (r == 0) say_fd("write", fd);
  return r;
}
REPLACE(my_ftruncate, ftruncate);

static int my_fsync(int fd) {
  int r = fsync(fd);
  if (r == 0) say_fd("hand", fd);
  return r;
}
REPLACE(my_fsync, fsync);

static int my_fcntl(int fd, int command, ...) {
  va_list list;
  va_start(list, command);
  void *argument = va_arg(list, void *);
  va_end(list);
  int r = fcntl(fd, command, argument);
  if (r != -1 && command == F_FULLFSYNC) say_fd("full", fd);
  if (r != -1 && command == F_BARRIERFSYNC) say_fd("hand", fd);
  return r;
}
REPLACE(my_fcntl, fcntl);

static int my_open(const char *path, int flags, ...) {
  va_list list;
  va_start(list, flags);
  int mode = va_arg(list, int);
  va_end(list);
  struct stat s;
  int kept = errno;
  int isNew = (flags & O_CREAT) && lstat(path, &s) != 0;
  errno = kept;
  int fd = open(path, flags, mode);
  if (fd >= 0 && isNew) say_fd("new", fd);
  return fd;
}
REPLACE(my_open, open);

static int my_copyfile(const char *from, const char *to, copyfile_state_t s, copyfile_flags_t f) {
  int r = copyfile(from, to, s, f);
  if (r == 0) say_path("new", to);
  return r;
}
REPLACE(my_copyfile, copyfile);

static int my_mkdir(const char *path, mode_t mode) {
  int r = mkdir(path, mode);
  if (r == 0) say_path("new", path);
  return r;
}
REPLACE(my_mkdir, mkdir);

static int my_mkdirat(int at, const char *path, mode_t mode) {
  int r = mkdirat(at, path, mode);
  int fd = r == 0 ? openat(at, path, O_RDONLY | O_DIRECTORY | O_CLOEXEC) : -1;
  if (fd >= 0) say_fd("new", fd), close(fd);
  return r;
}
REPLACE(my_mkdirat, mkdirat);

static int renamed(int r, const char *from, const char *to) {
  char full[MAXPATHLEN], old[MAXPATHLEN];
  if (r == 0 && realpath(to, full)) {
    // The old name is gone, but its directory isn't.
    char *copy = strdup(from), *slash = strrchr(copy, '/');
    const char *name = slash ? slash + 1 : from;
    if (slash) *slash = 0;
    char directory[MAXPATHLEN];
    if (realpath(slash ? copy : ".", directory)) {
      snprintf(old, sizeof old, "%s/%s", directory, name);
      say("rename", old, full);
    }
    free(copy);
  }
  return r;
}
static int my_rename(const char *from, const char *to) {
  return renamed(rename(from, to), from, to);
}
REPLACE(my_rename, rename);

static int my_renamex_np(const char *from, const char *to, unsigned flags) {
  return renamed(renamex_np(from, to, flags), from, to);
}
REPLACE(my_renamex_np, renamex_np);

static int my_renameatx_np(int a, const char *from, int b, const char *to, unsigned flags) {
  return renamed(renameatx_np(a, from, b, to, flags), from, to);
}
REPLACE(my_renameatx_np, renameatx_np);

static int my_unlink(const char *path) {
  char full[MAXPATHLEN];
  int known = realpath(path, full) != NULL;
  int r = unlink(path);
  if (r == 0 && known) say("gone", full, "");
  return r;
}
REPLACE(my_unlink, unlink);
