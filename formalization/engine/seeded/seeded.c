// Replaces the system's random sources by a seeded one for what the program
// itself draws, so that a run has the same ids each time. For tests only.
// Libraries of the system, such as SQLite and those for logs and preferences,
// draw at times that depend on the load, and would shift what follows. They
// keep the system's sources.
//
// The queues of the stores can run on the main queue, as all tasks then do (see
// runTasksInTurn in main.swift), so that a run is the same each time.
#include "seeded.h"
#include <Security/SecRandom.h>
#include <dispatch/dispatch.h>
#include <dlfcn.h>
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

static uint64_t state;
// Where the program is loaded, once it has given a seed
static void *program;
static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;

void seed_random_sources(uint64_t seed) {
  pthread_mutex_lock(&lock);
  program = dlsym(RTLD_MAIN_ONLY, "_mh_execute_header");
  if (!program) abort();
  state = seed;
  pthread_mutex_unlock(&lock);
}

static int is_program(const void *caller) {
  Dl_info info;
  return program && dladdr(caller, &info) && info.dli_fbase == program;
}

static void fill(void *bytes, size_t count) {
  pthread_mutex_lock(&lock);
  for (size_t i = 0; i < count; i++) {
    uint64_t z = (state += 0x9e3779b97f4a7c15);
    z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9;
    z = (z ^ (z >> 27)) * 0x94d049bb133111eb;
    ((uint8_t *)bytes)[i] = (uint8_t)(z ^ (z >> 31));
  }
  pthread_mutex_unlock(&lock);
}

// In this file, the names of the functions still mean the system's.
static void seeded_arc4random_buf(void *bytes, size_t count) {
  if (!is_program(__builtin_return_address(0))) return arc4random_buf(bytes, count);
  fill(bytes, count);
}
static int seeded_SecRandomCopyBytes(SecRandomRef source, size_t count, void *bytes) {
  if (!is_program(__builtin_return_address(0)))
    return SecRandomCopyBytes(source, count, bytes);
  fill(bytes, count);
  return errSecSuccess;
}

static int is_on_main_queue;
void run_stores_on_main_queue(void) { is_on_main_queue = 1; }
static int is_store(const char *label) {
  return is_on_main_queue && label && !strncmp(label, "LogStore ", 9);
}
static dispatch_queue_t seeded_dispatch_queue_create_with_target(
    const char *label, dispatch_queue_attr_t attributes, dispatch_queue_t target) {
  if (is_store(label)) target = dispatch_get_main_queue();
  return dispatch_queue_create_with_target(label, attributes, target);
}
static dispatch_queue_t seeded_dispatch_queue_create(
    const char *label, dispatch_queue_attr_t attributes) {
  if (is_store(label))
    return dispatch_queue_create_with_target(label, attributes, dispatch_get_main_queue());
  return dispatch_queue_create(label, attributes);
}

#define REPLACE(function) \
  __attribute__((used, section("__DATA,__interpose"))) static const struct { \
    const void *by, *original; \
  } replace_##function = {(const void *)seeded_##function, (const void *)function}
REPLACE(arc4random_buf);
REPLACE(SecRandomCopyBytes);
REPLACE(dispatch_queue_create_with_target);
REPLACE(dispatch_queue_create);
