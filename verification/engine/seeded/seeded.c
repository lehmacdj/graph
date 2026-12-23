// Replaces the system's random sources in this process by a seeded one, so that
// a run draws the same ids each time. For tests only.
#include "seeded.h"
#include <Security/SecRandom.h>
#include <pthread.h>
#include <stdlib.h>

static uint64_t state = 1;
static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;

void seed_random_sources(uint64_t seed) {
  pthread_mutex_lock(&lock);
  state = seed;
  pthread_mutex_unlock(&lock);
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

static void seeded_arc4random_buf(void *bytes, size_t count) { fill(bytes, count); }
static int seeded_SecRandomCopyBytes(SecRandomRef source, size_t count, void *bytes) {
  fill(bytes, count);
  return errSecSuccess;
}

#define REPLACE(function) \
  __attribute__((used, section("__DATA,__interpose"))) static const struct { \
    const void *by, *original; \
  } replace_##function = {(const void *)seeded_##function, (const void *)function}
REPLACE(arc4random_buf);
REPLACE(SecRandomCopyBytes);
