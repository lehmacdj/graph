// Copies a graph's directory at random moments between two steps of a program that
// writes to it, as a program that is killed there leaves it, and says what a power
// failure would take from its files besides. For tests only.
//
// What isn't on stable storage: fsync only hands a file, or the names in a directory,
// to the drive. The next F_FULLFSYNC of anything makes durable what the drive has been
// given. The database counts as written with all that it was given, since a drive may
// store what comes later first.
#include "seeded.h"
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/clonefile.h>
#include <sys/param.h>
#include <sys/stat.h>
#include <unistd.h>

#define REPLACE(function) \
  __attribute__((used, section("__DATA,__interpose"))) static const struct { \
    const void *by, *original; \
  } replace_##function = {(const void *)watched_##function, (const void *)function}
// Set while this file itself works on files
static _Thread_local int is_inside;

enum { changed = 1, given = 2 };
struct item {
  char *path;
  int is_name, state;
  struct item *next;
};
static struct item *items;
static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static char root[MAXPATHLEN], copies[MAXPATHLEN];
static uint64_t random_state;
static int is_watching, count, most, near;

static uint32_t draw(void) {
  random_state = random_state * 6364136223846793005u + 1442695040888963407u;
  return (uint32_t)(random_state >> 33);
}

static void drop(const char *path, int is_name) {
  for (struct item **at = &items; *at;) {
    struct item *item = *at;
    if (item->is_name == is_name && !strcmp(item->path, path)) {
      *at = item->next;
      free(item->path);
      free(item);
    } else {
      at = &item->next;
    }
  }
}

static void add(const char *path, int is_name, int state) {
  drop(path, is_name);
  struct item *item = malloc(sizeof *item);
  *item = (struct item){strdup(path), is_name, state, items};
  items = item;
}

static int is_directly_in(const char *path, const char *directory) {
  size_t length = strlen(directory);
  return !strncmp(path, directory, length) && path[length] == '/' &&
         !strchr(path + length + 1, '/');
}

static void hand(const char *path) {
  for (struct item *item = items; item; item = item->next)
    if (item->is_name ? is_directly_in(item->path, path) : !strcmp(item->path, path))
      item->state = given;
}

static void flush(void) {
  for (struct item **at = &items; *at;) {
    struct item *item = *at;
    if (item->state == given) {
      *at = item->next;
      free(item->path);
      free(item);
    } else {
      at = &item->next;
    }
  }
}

static void list(const char *graph, const char *to) {
  FILE *file = fopen(to, "w");
  if (!file) abort();
  size_t length = strlen(graph);
  for (struct item *item = items; item; item = item->next)
    if (!strncmp(item->path, graph, length) && item->path[length] == '/')
      fprintf(file, "%s\t%s\t%s\n", item->is_name ? "name" : "content",
              item->state == given ? "given" : "changed", item->path + length + 1);
  fclose(file);
}

// Perhaps the program is killed now, and the power fails.
static void step(const char *path) {
  if (!is_watching || strncmp(path, root, strlen(root))) return;
  char graph[MAXPATHLEN];
  strlcpy(graph, path, sizeof graph);
  char *end = strstr(graph + strlen(root), "/blobs");
  if (!end) end = strstr(graph + strlen(root), "/graph.sqlite3");
  if (!end) return;
  *end = 0;
  // Mostly while files get their names, and until a transaction refers to them
  if (near > 0) near--;
  if (count >= most || draw() % (near ? 6 : 300)) return;
  char to[MAXPATHLEN + 16];
  snprintf(to, sizeof to, "%s/%d", copies, count);
  if (clonefile(graph, to, 0)) abort();
  strlcat(to, ".lost", sizeof to);
  list(graph, to);
  count++;
}

static int path_of(int fd, char *path) {
  struct stat status;
  return !fstat(fd, &status) && (S_ISREG(status.st_mode) || S_ISDIR(status.st_mode)) &&
         fcntl(fd, F_GETPATH, path) != -1;
}

#define WATCHED(body) \
  do { \
    if (is_inside) break; \
    int kept = errno; \
    is_inside = 1; \
    pthread_mutex_lock(&lock); \
    if (is_watching) body \
    pthread_mutex_unlock(&lock); \
    is_inside = 0; \
    errno = kept; \
  } while (0)

static void wrote(int fd) {
  char path[MAXPATHLEN];
  WATCHED({
    if (path_of(fd, path)) {
      if (strstr(path, "/blobs/")) add(path, 0, changed);
      step(path);
    }
  });
}

static void flushed(int fd, int is_full) {
  char path[MAXPATHLEN];
  WATCHED({
    if (path_of(fd, path)) {
      hand(path);
      if (is_full) flush();
      step(path);
    }
  });
}

static void made(const char *given_path) {
  char path[MAXPATHLEN];
  WATCHED({
    if (realpath(given_path, path) && strstr(path, "/blobs")) {
      add(path, 1, changed);
      step(path);
    }
  });
}

static ssize_t watched_write(int fd, const void *bytes, size_t size) {
  ssize_t result = write(fd, bytes, size);
  if (result > 0) wrote(fd);
  return result;
}
REPLACE(write);

static ssize_t watched_pwrite(int fd, const void *bytes, size_t size, off_t offset) {
  ssize_t result = pwrite(fd, bytes, size, offset);
  if (result > 0) wrote(fd);
  return result;
}
REPLACE(pwrite);

static int watched_fsync(int fd) {
  int result = fsync(fd);
  if (!result) flushed(fd, 0);
  return result;
}
REPLACE(fsync);

static int watched_fcntl(int fd, int command, ...) {
  va_list list;
  va_start(list, command);
  void *argument = va_arg(list, void *);
  va_end(list);
  int result = fcntl(fd, command, argument);
  if (result != -1 && command == F_FULLFSYNC) flushed(fd, 1);
  return result;
}
REPLACE(fcntl);

static int watched_open(const char *path, int flags, ...) {
  va_list list;
  va_start(list, flags);
  int mode = va_arg(list, int);
  va_end(list);
  struct stat status;
  int kept = errno;
  int is_new = (flags & O_CREAT) && lstat(path, &status);
  errno = kept;
  int fd = open(path, flags, mode);
  if (fd >= 0 && is_new) made(path);
  return fd;
}
REPLACE(open);

static int watched_mkdir(const char *path, mode_t mode) {
  int result = mkdir(path, mode);
  if (!result) made(path);
  return result;
}
REPLACE(mkdir);

static int watched_rename(const char *from, const char *to) {
  char old[MAXPATHLEN], new[MAXPATHLEN];
  int is_known = realpath(from, old) != NULL;
  int result = rename(from, to);
  if (result || !is_known || !realpath(to, new)) return result;
  WATCHED({
    drop(old, 1);
    drop(new, 0);
    for (struct item *item = items; item; item = item->next)
      if (!item->is_name && !strcmp(item->path, old)) {
        free(item->path);
        item->path = strdup(new);
      }
    if (strstr(new, "/blobs/")) {
      add(new, 1, changed);
      near = 60;
      step(new);
    }
  });
  return result;
}
REPLACE(rename);

void watch_files(const char *directory, const char *to, uint64_t seed) {
  pthread_mutex_lock(&lock);
  if (!realpath(directory, root)) abort();
  strlcpy(copies, to, sizeof copies);
  random_state = seed;
  count = near = 0;
  most = 80;
  is_watching = 1;
  pthread_mutex_unlock(&lock);
}

void copied_files(const char *from, const char *to) {
  char old[MAXPATHLEN], new[MAXPATHLEN], path[2 * MAXPATHLEN];
  if (!realpath(from, old) || !realpath(to, new)) abort();
  size_t length = strlen(new);
  pthread_mutex_lock(&lock);
  for (struct item **at = &items; *at;) {
    struct item *item = *at;
    if (!strncmp(item->path, new, length) && item->path[length] == '/') {
      *at = item->next;
      free(item->path);
      free(item);
    } else {
      at = &item->next;
    }
  }
  length = strlen(old);
  for (struct item *item = items; item; item = item->next)
    if (!strncmp(item->path, old, length) && item->path[length] == '/') {
      snprintf(path, sizeof path, "%s%s", new, item->path + length);
      struct item *copy = malloc(sizeof *copy);
      *copy = (struct item){strdup(path), item->is_name, item->state, items};
      items = copy;
    }
  pthread_mutex_unlock(&lock);
}

int stop_killing(void) {
  pthread_mutex_lock(&lock);
  most = 0;
  pthread_mutex_unlock(&lock);
  return count;
}

void go_on_after_kill(const char *graph, int is_name, int is_given, const char *path) {
  char full[2 * MAXPATHLEN];
  if (!realpath(graph, full)) abort();
  strlcat(full, "/", sizeof full);
  strlcat(full, path, sizeof full);
  pthread_mutex_lock(&lock);
  add(full, is_name, is_given ? given : changed);
  pthread_mutex_unlock(&lock);
}

void list_losses(const char *graph, const char *to) {
  char full[MAXPATHLEN];
  if (!realpath(graph, full)) abort();
  // The lock is held, so this file must not be watched.
  is_inside = 1;
  pthread_mutex_lock(&lock);
  list(full, to);
  pthread_mutex_unlock(&lock);
  is_inside = 0;
}

void stop_watching_files(void) {
  pthread_mutex_lock(&lock);
  is_watching = 0;
  while (items) {
    struct item *item = items;
    items = item->next;
    free(item->path);
    free(item);
  }
  pthread_mutex_unlock(&lock);
}
