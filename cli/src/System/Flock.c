/* A wait for a file lock that can always be ended (System.Flock).
 *
 * A signal ends flock only while it waits in the kernel. One that comes just
 * before that runs its handler and is gone, and flock then waits on. So the
 * handler here doesn't return into the wait but jumps out of it, whether flock
 * has begun or not. Jumping out is allowed because flock is only a call to the
 * system, with nothing of its own that it would leave half done.
 *
 * Each wait has a thread of its own, since a thread of GHC's runtime must not
 * be jumped about in. A program without this handler ignores SIGURG, and so do
 * the programs that this one starts. */

#include <HsFFI.h>
#include <errno.h>
#include <pthread.h>
#include <sched.h>
#include <setjmp.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdbool.h>
#include <stdlib.h>
#include <sys/file.h>

struct lock_wait {
  pthread_t thread;
  int fd;
  int operation;
  HsStablePtr ended; /* an MVar that is filled when the wait has ended */
  int error;         /* of flock, or 0 */
  sigjmp_buf before;
  atomic_bool can_jump;
  atomic_bool stopped;
  pthread_mutex_t signalling; /* held while the thread is sent a signal */
  bool is_over;               /* no signal may be sent any more */
};

static pthread_once_t prepared = PTHREAD_ONCE_INIT;

/* The wait of a thread. (Not _Thread_local: on macOS the first use of such a
 * variable in a thread allocates it, which a signal handler must not do.) */
static pthread_key_t current;

static void jump_out(int signal) {
  (void)signal;
  struct lock_wait *wait = pthread_getspecific(current);
  if (wait && wait->can_jump)
    siglongjmp(wait->before, 1);
}

static void prepare(void) {
  pthread_key_create(&current, NULL);
  /* SA_NODEFER, and no mask in sigsetjmp: so the jump has no mask to restore,
   * which on macOS would set it for every thread. */
  struct sigaction action = {
    .sa_handler = jump_out,
    .sa_flags = SA_NODEFER | SA_RESTART,
  };
  sigaction(SIGURG, &action, NULL);
}

static void *wait_for_lock(void *argument) {
  struct lock_wait *wait = argument;
  pthread_setspecific(current, wait);
  sigsetjmp(wait->before, 0);
  wait->can_jump = true;
  /* A signal before this line has done nothing, but then stopped is set. One
   * after it jumps back to sigsetjmp. */
  while (!wait->stopped) {
    wait->error = flock(wait->fd, wait->operation) == 0 ? 0 : errno;
    if (wait->error != EINTR)
      break;
  }
  wait->can_jump = false;
  /* A signal must not find this thread while it ends, when its stack is gone
   * already. None is sent after this, and one that was sent is handled before
   * the next call to the system returns. */
  pthread_mutex_lock(&wait->signalling);
  wait->is_over = true;
  pthread_mutex_unlock(&wait->signalling);
  sched_yield();
  hs_try_putmvar(-1, wait->ended);
  hs_thread_done();
  return NULL;
}

/* Begin to wait for the lock. NULL if that fails, with errno. */
struct lock_wait *graph_lock_wait_begin(
    int fd, int operation, HsStablePtr ended) {
  pthread_once(&prepared, prepare);
  /* The program may have been started with the signal blocked. (The new thread
   * gets the mask of this one. The runtime sets masks too, during a garbage
   * collection, but blocks only signals that have a Haskell handler.) */
  sigset_t stopping;
  sigemptyset(&stopping);
  sigaddset(&stopping, SIGURG);
  sigprocmask(SIG_UNBLOCK, &stopping, NULL);
  struct lock_wait *wait = calloc(1, sizeof *wait);
  if (!wait) {
    hs_free_stable_ptr(ended);
    errno = ENOMEM;
    return NULL;
  }
  wait->fd = fd;
  wait->operation = operation;
  wait->ended = ended;
  pthread_mutex_init(&wait->signalling, NULL);
  int error = pthread_create(&wait->thread, NULL, wait_for_lock, wait);
  if (error) {
    pthread_mutex_destroy(&wait->signalling);
    free(wait);
    hs_free_stable_ptr(ended);
    errno = error;
    return NULL;
  }
  return wait;
}

/* After the wait has ended: the error of flock, or 0 */
int graph_lock_wait_finish(struct lock_wait *wait) {
  pthread_join(wait->thread, NULL);
  pthread_mutex_destroy(&wait->signalling);
  int error = wait->error;
  free(wait);
  return error;
}

/* End the wait. The lock may have been taken before that. */
void graph_lock_wait_stop(struct lock_wait *wait) {
  wait->stopped = true;
  pthread_mutex_lock(&wait->signalling);
  if (!wait->is_over)
    pthread_kill(wait->thread, SIGURG);
  pthread_mutex_unlock(&wait->signalling);
  graph_lock_wait_finish(wait);
}
