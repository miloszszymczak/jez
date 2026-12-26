// Runs the work of 'Future's. Only programs with JEZ_THREADS have this.
//
// Each `Future` that has started is a fiber: a lightweight thread with a stack
// of its own. Workers, one thread per processor core, run the fibers. When a
// fiber has to wait, its worker saves where it is and goes on with another one.
// A fiber stays on the worker that started it, so code can keep the address of
// the thread's data. Work that no worker has started yet can go to any of them.
//
// Cancelling only sets a mark and wakes the fiber if it waits. The compiler's
// code asks for the mark after every call that can wait, and then returns from
// all functions, which frees their data.
//
// `main` runs on the first thread of the program, which runs nothing else. So
// `main` goes on as soon as what it waits for is there.
//
// A worker that has to wait for the network gets a poll: a `kqueue` or `epoll`,
// in which it then waits for everything when it has nothing to do.

#include <errno.h>
#include <time.h>

// For a program that hasn't started a `Future`. Nobody else could finish what it waits for,
// so without a limit it is stuck, and otherwise the time just passes. Returns the status.
static int32_t wait_alone(int64_t seconds, int32_t nanoseconds) {
  if (seconds < 0) return 3;
  fflush(stdout);
  struct timespec rest = {(time_t)seconds, nanoseconds};
  while (nanosleep(&rest, &rest) != 0 && errno == EINTR) {
  }
  return 0;
}

#ifdef JEZ_THREADS

#include <errno.h>
#include <fcntl.h>
#include <sys/mman.h>
#ifdef __APPLE__
#include <sys/event.h>
#else
#include <poll.h>
#include <signal.h>
#include <sys/epoll.h>
#include <sys/eventfd.h>
// The headers only have this with _GNU_SOURCE, which would change what `strerror_r` does.
int ppoll(struct pollfd *files, nfds_t count, const struct timespec *limit, const sigset_t *signals);
#endif

#if defined __has_feature
#if __has_feature(thread_sanitizer)
#define JEZ_FINDS_RACES
void *__tsan_get_current_fiber(void);
void *__tsan_create_fiber(unsigned flags);
void __tsan_destroy_fiber(void *fiber);
void __tsan_switch_to_fiber(void *fiber, unsigned flags);
#endif
#endif

typedef struct Fiber Fiber;
typedef struct Worker Worker;

typedef struct {
  void *task;
  Array *state;
} Task;

// Lies at the upper end of its own stack.
struct Fiber {
  void *position;  // of the stack, while it doesn't run
  Worker *worker;
  Fiber *next;  // in a list
  char *stack;
  Fiber *older, *newer;  // among those of the worker that haven't ended
  void *task;
  Array *state;           // of its `Future`
  _Atomic bool waits;     // Whoever sets it back has to call `wake`.
  bool needs_others;      // while it waits, because only they can wake it
  bool goes_on;           // even if something cancels it now
  _Atomic bool is_marked;  // as cancelled
  int held;               // how many functions can't be left early
  int64_t wakes_at;
  int64_t place;  // among the sleeping ones, or -1
#ifdef JEZ_FINDS_RACES
  void *race_fiber;
#endif
};

struct Worker {
  pthread_mutex_t lock;  // for the fields up to `is_called`
  pthread_cond_t changed;
  Task *tasks;  // a ring of work that hasn't started
  int64_t capacity, first;
  _Atomic int64_t count;
  Fiber *ready, *last_ready;  // fibers that can go on
  bool is_called;             // there is new work somewhere
  bool has_poll;
  _Atomic bool is_in_poll;  // Only the thread itself sets it back, without the lock.
  int poll, bell;           // `bell` ends the wait in an `epoll`
  bool has_files;           // for the poll, with `poll_lock`

  // Only for the thread itself.
  Fiber *current;
  Fiber *finished;
  void *position;  // of the thread's own stack, while a fiber runs
  uint32_t runs;   // of fibers
  Fiber *unused;   // stacks of finished fibers
  int unused_count;
  Fiber *newest;  // of those that haven't ended
  bool has_called_all;  // after `main`
  Fiber **sleeping;  // a heap, with the one that wakes first at 0
  int64_t sleeping_count, sleeping_capacity;
  Worker *next_idle;
  bool is_idle;  // with `idle_lock`
  pthread_t thread;
#ifdef JEZ_FINDS_RACES
  void *race_fiber;
#endif
};

static struct {
  Worker *workers;  // the first one is for `main`
  int count;
  // How many tasks haven't ended, plus `ACTIVE` for each of them and `main` that
  // doesn't wait for others. If none is left, nothing can ever go on.
  _Atomic int64_t counts;
  _Atomic bool is_stuck;
  pthread_mutex_t idle_lock;
  Worker *idle;
  _Atomic int idle_count;
  _Atomic bool cancels_all;
  int64_t cancels_at;  // for tests
  _Atomic bool ends;
  pthread_mutex_t end_lock;
  bool main_waits;
  Fiber main;
} pool = {.idle_lock = PTHREAD_MUTEX_INITIALIZER, .end_lock = PTHREAD_MUTEX_INITIALIZER};

#define ACTIVE ((int64_t)1 << 32)

static int64_t clock_steady(void) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return (int64_t)now.tv_sec * 1000000000 + now.tv_nsec;
}

// Stacks

// Saves the registers that a function has to keep and the position of the stack
// in `*from`, and goes on where `to` was saved.
void jez_switch(void **from, void *to);

#ifdef __APPLE__
#define SYMBOL(name) "_" name
#else
#define SYMBOL(name) name
#endif

#if defined __aarch64__
#define SAVED_BYTES 160
#define SAVED_RETURN 11
__asm__(".text\n.globl " SYMBOL("jez_switch") "\n.p2align 2\n" SYMBOL("jez_switch") ":\n"
        "  sub sp, sp, #160\n"
        "  stp x19, x20, [sp]\n"
        "  stp x21, x22, [sp, #16]\n"
        "  stp x23, x24, [sp, #32]\n"
        "  stp x25, x26, [sp, #48]\n"
        "  stp x27, x28, [sp, #64]\n"
        "  stp x29, x30, [sp, #80]\n"
        "  stp d8, d9, [sp, #96]\n"
        "  stp d10, d11, [sp, #112]\n"
        "  stp d12, d13, [sp, #128]\n"
        "  stp d14, d15, [sp, #144]\n"
        "  mov x9, sp\n"
        "  str x9, [x0]\n"
        "  mov sp, x1\n"
        "  ldp x19, x20, [sp]\n"
        "  ldp x21, x22, [sp, #16]\n"
        "  ldp x23, x24, [sp, #32]\n"
        "  ldp x25, x26, [sp, #48]\n"
        "  ldp x27, x28, [sp, #64]\n"
        "  ldp x29, x30, [sp, #80]\n"
        "  ldp d8, d9, [sp, #96]\n"
        "  ldp d10, d11, [sp, #112]\n"
        "  ldp d12, d13, [sp, #128]\n"
        "  ldp d14, d15, [sp, #144]\n"
        "  add sp, sp, #160\n"
        "  ret\n");
#elif defined __x86_64__
// One more than the seven, so that the stack is aligned as after a call.
#define SAVED_BYTES 64
#define SAVED_RETURN 6
__asm__(".text\n.globl " SYMBOL("jez_switch") "\n.p2align 4\n" SYMBOL("jez_switch") ":\n"
        "  pushq %rbp\n"
        "  pushq %rbx\n"
        "  pushq %r12\n"
        "  pushq %r13\n"
        "  pushq %r14\n"
        "  pushq %r15\n"
        "  movq %rsp, (%rdi)\n"
        "  movq %rsi, %rsp\n"
        "  popq %r15\n"
        "  popq %r14\n"
        "  popq %r13\n"
        "  popq %r12\n"
        "  popq %rbx\n"
        "  popq %rbp\n"
        "  retq\n");
#else
#error "jez has no code that changes stacks for this processor"
#endif

// As much as `main` usually has. The system only gives memory to the part that is used.
#define STACK_BYTES ((size_t)8 << 20)

static void end_fiber(Worker *worker);
void jez_run_task(void *task);  // in the compiler's code. It takes over the task.

static void begin_work(Fiber *fiber);
static void end_work(Fiber *fiber);

static void delete_drafts(const void *writer);  // in 'io.c'

static void run_fiber(void) {
  Worker *worker = own->worker;
  Fiber *fiber = worker->current;
  begin_work(fiber);
  jez_run_task(fiber->task);
  // If it was cancelled while it wrote a file.
  delete_drafts(fiber);
  end_work(fiber);
  end_fiber(worker);
  abort();
}

static void protect_end(char *stack) {
  size_t page = (size_t)sysconf(_SC_PAGESIZE);
#ifdef __linux__
  // New systems can do this without counting it as another area, of which a program can only have 65,530.
  if (madvise(stack, page, 102) == 0) return;
#endif
  if (mprotect(stack, page, PROT_NONE) != 0) jez_stop("too many Futures wait at the same time", 38);
}

static Fiber *new_fiber(Worker *worker, Task work) {
  Fiber *fiber = worker->unused;
  char *stack;
  if (fiber != NULL) {
    worker->unused = fiber->next;
    worker->unused_count--;
    stack = fiber->stack;
  } else {
    stack = mmap(NULL, STACK_BYTES, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
    if (stack == MAP_FAILED) jez_stop("too many Futures wait at the same time", 38);
    protect_end(stack);
    fiber = (Fiber *)(stack + STACK_BYTES - (sizeof(Fiber) + 15) / 16 * 16);
  }
  void **saved = (void **)((char *)fiber - SAVED_BYTES);
  memset(saved, 0, SAVED_BYTES);
  saved[SAVED_RETURN] = (void *)run_fiber;
  *fiber = (Fiber){.position = saved, .worker = worker, .stack = stack, .older = worker->newest, .task = work.task, .state = work.state, .place = -1};
  if (worker->newest != NULL) worker->newest->newer = fiber;
  worker->newest = fiber;
#ifdef JEZ_FINDS_RACES
  fiber->race_fiber = __tsan_create_fiber(0);
#endif
  return fiber;
}

static void reuse_stack(Worker *worker, Fiber *fiber) {
  if (fiber->older != NULL) fiber->older->newer = fiber->newer;
  if (fiber->newer != NULL) fiber->newer->older = fiber->older;
  else worker->newest = fiber->older;
#ifdef JEZ_FINDS_RACES
  __tsan_destroy_fiber(fiber->race_fiber);
#endif
  if (worker->unused_count == 64) {
    munmap(fiber->stack, STACK_BYTES);
    return;
  }
  fiber->next = worker->unused;
  worker->unused = fiber;
  worker->unused_count++;
}

// Lets a fiber run until it waits or ends.
static void run(Worker *worker, Fiber *fiber) {
  worker->current = fiber;
#ifdef JEZ_FINDS_RACES
  __tsan_switch_to_fiber(fiber->race_fiber, 0);
#endif
  jez_switch(&worker->position, fiber->position);
  worker->current = NULL;
  if (worker->finished != NULL) {
    reuse_stack(worker, worker->finished);
    worker->finished = NULL;
  }
}

static void leave_fiber(Worker *worker, Fiber *fiber) {
#ifdef JEZ_FINDS_RACES
  __tsan_switch_to_fiber(worker->race_fiber, 0);
#endif
  jez_switch(&fiber->position, worker->position);
}

// Waiting

static void wait_until(Worker *worker, int64_t time) {
  int64_t left = time - clock_steady();
  if (left <= 0) return;
  // A day at most, because some systems reject long times.
  if (left > 86400000000000) left = 86400000000000;
#ifdef __APPLE__
  struct timespec rest = {left / 1000000000, left % 1000000000};
  pthread_cond_timedwait_relative_np(&worker->changed, &worker->lock, &rest);
#else
  int64_t end = clock_steady() + left;
  struct timespec until = {end / 1000000000, end % 1000000000};
  pthread_cond_timedwait(&worker->changed, &worker->lock, &until);
#endif
}

static void socket_event(void *socket, bool can_read, bool can_write);  // in 'net.c'

static pthread_mutex_t poll_lock = PTHREAD_MUTEX_INITIALIZER;

// Returns false if the system has no more files.
static bool open_poll(Worker *worker) {
#ifdef __APPLE__
  int poll = kqueue(), bell = -1;
  if (poll < 0) return false;
  fcntl(poll, F_SETFD, FD_CLOEXEC);
  struct kevent add;
  EV_SET(&add, 1, EVFILT_USER, EV_ADD | EV_CLEAR, 0, 0, NULL);
  bool is_made = kevent(poll, &add, 1, NULL, 0, NULL) == 0;
#else
  int poll = epoll_create1(EPOLL_CLOEXEC);
  if (poll < 0) return false;
  int bell = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
  struct epoll_event add = {.events = EPOLLIN | EPOLLET, .data.ptr = NULL};
  bool is_made = bell >= 0 && epoll_ctl(poll, EPOLL_CTL_ADD, bell, &add) == 0;
#endif
  if (!is_made) {
    int error = errno;
    close(poll);
    if (bell >= 0) close(bell);
    errno = error;
    return false;
  }
  worker->poll = poll;
  worker->bell = bell;
  worker->has_files = true;
  return true;
}

// Gives a poll to the worker that this runs on. The first call opens the files for
// all of them, because later the connections could have used up all files.
static bool make_poll(Worker *worker) {
  if (worker->has_poll) return true;
  pthread_mutex_lock(&poll_lock);
  bool is_open = worker->has_files || open_poll(worker);
  int error = errno;
  for (int i = 0; is_open && i < pool.count; i++)
    if (!pool.workers[i].has_files && !open_poll(&pool.workers[i])) break;
  pthread_mutex_unlock(&poll_lock);
  if (!is_open) {
    errno = error;
    return false;
  }
  // Only from now on, `ring` uses it.
  pthread_mutex_lock(&worker->lock);
  worker->has_poll = true;
  pthread_mutex_unlock(&worker->lock);
  return true;
}

// Ends the wait of a worker. Needs its lock.
static void ring(Worker *worker) {
  if (!worker->has_poll) {
    pthread_cond_signal(&worker->changed);
    return;
  }
  // Otherwise, it looks at everything again before it waits.
  if (!worker->is_in_poll) return;
#ifdef __APPLE__
  struct kevent call;
  EV_SET(&call, 1, EVFILT_USER, 0, NOTE_TRIGGER, 0, NULL);
  kevent(worker->poll, &call, 1, NULL, 0, NULL);
#else
  uint64_t one = 1;
  if (write(worker->bell, &one, sizeof one) < 0) return;  // It rings already.
#endif
}

// Wakes the fibers whose sockets are ready. If there are none, it waits for this
// many nanoseconds, or without a limit if that is negative.
static void look_at_poll(Worker *worker, int64_t left) {
  enum { MOST = 128 };
#ifdef __APPLE__
  struct kevent events[MOST];
  // A day at most, because some systems reject long times.
  if (left > 86400000000000) left = 86400000000000;
  struct timespec rest = {left / 1000000000, left % 1000000000};
  int count = kevent(worker->poll, NULL, 0, events, MOST, left < 0 ? NULL : &rest);
  worker->is_in_poll = false;
  for (int i = 0; i < count; i++)
    if (events[i].filter != EVFILT_USER) socket_event(events[i].udata, events[i].filter == EVFILT_READ, events[i].filter == EVFILT_WRITE);
#else
  struct epoll_event events[MOST];
  if (left > 0 && left < 10000000) {
    // `epoll_wait` only knows milliseconds.
    struct timespec rest = {0, left};
    struct pollfd all = {.fd = worker->poll, .events = POLLIN};
    ppoll(&all, 1, &rest, NULL);
    left = 0;
  }
  if (left > 86400000000000) left = 86400000000000;
  int count = epoll_wait(worker->poll, events, MOST, left < 0 ? -1 : (int)((left + 999999) / 1000000));
  worker->is_in_poll = false;
  for (int i = 0; i < count; i++) {
    uint32_t found = events[i].events;
    if (events[i].data.ptr != NULL)
      socket_event(events[i].data.ptr, found & (EPOLLIN | EPOLLRDHUP | EPOLLHUP | EPOLLERR), found & (EPOLLOUT | EPOLLHUP | EPOLLERR));
  }
#endif
}

// Waits until something calls `ring`, until one of its sockets is ready or until
// this time, if it isn't 0. It can end too early. Needs the lock, which others can have in the meantime.
static void rest(Worker *worker, int64_t time) {
  if (worker->has_poll) {
    int64_t left = time == 0 ? -1 : time - clock_steady();
    if (time != 0 && left < 0) left = 0;
    worker->is_in_poll = true;
    pthread_mutex_unlock(&worker->lock);
    look_at_poll(worker, left);
    pthread_mutex_lock(&worker->lock);
  } else if (time != 0) wait_until(worker, time);
  else pthread_cond_wait(&worker->changed, &worker->lock);
}

static Fiber *pop_ready(Worker *worker) {
  Fiber *fiber = worker->ready;
  if (fiber != NULL) worker->ready = fiber->next;
  return fiber;
}

// Lets a fiber go on that has called `leave`. Any thread can call this, also before the fiber has left its stack.
static void wake(Fiber *fiber) {
  Worker *worker = fiber->worker;
  fiber->next = NULL;
  pthread_mutex_lock(&worker->lock);
  if (worker->ready == NULL) worker->ready = fiber;
  else worker->last_ready->next = fiber;
  worker->last_ready = fiber;
  ring(worker);
  pthread_mutex_unlock(&worker->lock);
}

// Lets a fiber go on that waits for several things, if none of the others has done it.
static void wake_waiting(Fiber *fiber) {
  if (!atomic_exchange(&fiber->waits, false)) return;
  if (fiber->needs_others) pool.counts += ACTIVE;
  wake(fiber);
}

// `main` then stops the program, because it can say where it waits.
static void end_stuck(void) {
  if (pool.cancels_all) return;
  pool.is_stuck = true;
  wake_waiting(&pool.main);
}

static bool is_stuck(Fiber *fiber) { return fiber == &pool.main && pool.is_stuck; }

// Whoever wakes the fiber adds it again, before it can wait itself.
static void count_wait(Fiber *fiber) {
  if (fiber->needs_others && atomic_fetch_sub(&pool.counts, ACTIVE) < 2 * ACTIVE) end_stuck();
}

static bool is_cancelled(Fiber *fiber) {
  return fiber != &pool.main && fiber->held == 0 && (fiber->is_marked || pool.cancels_all);
}

// Waits until something calls `wake` for this fiber. `main` stops at a time, if it is not 0.
static void leave(Worker *worker, int64_t time) {
  Fiber *fiber = worker->current;
  if (fiber == &pool.main) {
    pthread_mutex_lock(&worker->lock);
    while (pop_ready(worker) == NULL) {
      if (time == 0 || clock_steady() < time) rest(worker, time);
      else if (atomic_exchange(&fiber->waits, false)) break;
      else time = 0;  // Something else was faster.
    }
    pthread_mutex_unlock(&worker->lock);
    return;
  }
  // Another fiber can put together a text in the meantime.
  Own *mine = own;
  bool was_capturing = mine->is_capturing;
  char *captured = mine->captured;
  size_t start = mine->captured_start, length = mine->captured_length, capacity = mine->captured_capacity;
  if (was_capturing) {
    mine->is_capturing = false;
    mine->captured = NULL;
    mine->captured_start = mine->captured_length = mine->captured_capacity = 0;
  }
  leave_fiber(worker, fiber);
  if (was_capturing) {
    free(mine->captured);
    mine->is_capturing = true;
    mine->captured = captured;
    mine->captured_start = start;
    mine->captured_length = length;
    mine->captured_capacity = capacity;
  }
}

static void swap_sleeping(Worker *worker, int64_t a, int64_t b) {
  Fiber *old = worker->sleeping[a];
  worker->sleeping[a] = worker->sleeping[b];
  worker->sleeping[b] = old;
  worker->sleeping[a]->place = a;
  old->place = b;
}

// Puts a fiber where it belongs after its time or its place has changed.
static void sort_sleeping(Worker *worker, int64_t i) {
  Fiber **sleeping = worker->sleeping;
  for (; i > 0 && sleeping[(i - 1) / 2]->wakes_at > sleeping[i]->wakes_at; i = (i - 1) / 2) swap_sleeping(worker, i, (i - 1) / 2);
  for (;;) {
    int64_t next = i * 2 + 1;
    if (next >= worker->sleeping_count) break;
    if (next + 1 < worker->sleeping_count && sleeping[next + 1]->wakes_at < sleeping[next]->wakes_at) next++;
    if (sleeping[i]->wakes_at <= sleeping[next]->wakes_at) break;
    swap_sleeping(worker, i, next);
    i = next;
  }
}

static void add_sleeping(Worker *worker, Fiber *fiber) {
  if (worker->sleeping_count == worker->sleeping_capacity) {
    worker->sleeping_capacity = worker->sleeping_capacity * 2 + 16;
    worker->sleeping = realloc(worker->sleeping, (size_t)worker->sleeping_capacity * sizeof(Fiber *));
    if (worker->sleeping == NULL) out_of_memory();
  }
  int64_t i = worker->sleeping_count++;
  worker->sleeping[i] = fiber;
  fiber->place = i;
  sort_sleeping(worker, i);
}

static void remove_sleeping(Worker *worker, Fiber *fiber) {
  int64_t i = fiber->place;
  if (i < 0) return;
  Fiber *last = worker->sleeping[--worker->sleeping_count];
  fiber->place = -1;
  if (last == fiber) return;
  worker->sleeping[i] = last;
  last->place = i;
  sort_sleeping(worker, i);
}

// Before a fiber waits, it calls `begin_wait`, tells everything that can wake it
// about itself, and then calls `wait_for_call`. The time is one of `clock_steady`, or 0 for no limit.
// It can wake too early, so it has to look whether what it waits for is there.

// `needs_others` is false if time or something outside of the program can wake it.
static void begin_wait(Fiber *fiber, bool needs_others) {
  fiber->needs_others = needs_others;
  fiber->waits = true;
}

static void wait_for_call(Worker *worker, int64_t time) {
  Fiber *fiber = worker->current;
  // If something has woken it already, it has to leave, so that `wake` doesn't count for the next time.
  if (is_cancelled(fiber) && atomic_exchange(&fiber->waits, false)) return;
  if (time != 0 && fiber != &pool.main) {
    fiber->wakes_at = time;
    add_sleeping(worker, fiber);
  }
  count_wait(fiber);
  leave(worker, time);
  remove_sleeping(worker, fiber);
}

static void end_wait_early(Worker *worker) {
  if (atomic_exchange(&worker->current->waits, false)) return;
  count_wait(worker->current);
  leave(worker, 0);
}

static int64_t time_after(int64_t seconds, int32_t nanoseconds) {
  int64_t now = clock_steady();
  // 292 years at most.
  return seconds > (INT64_MAX - now) / 1000000000 - 1 ? INT64_MAX : now + seconds * 1000000000 + nanoseconds;
}

// Returns whether a fiber has slept. Otherwise, the whole thread has to.
static bool sleep_in_fiber(int64_t seconds, int32_t nanoseconds) {
  Worker *worker = own->worker;
  if (worker == NULL || worker->current == &pool.main) return false;
  int64_t end = time_after(seconds, nanoseconds);
  while (!is_cancelled(worker->current) && clock_steady() < end) {
    begin_wait(worker->current, false);
    wait_for_call(worker, end);
  }
  return true;
}

// Work that waits for the system, such as reading a file, would stop all fibers
// of the worker. So it runs on a thread that has nothing else to do.

typedef struct Job {
  void (*work)(void *);
  void *data;
  Fiber *fiber;
  struct Job *next;
} Job;

static struct {
  pthread_mutex_t lock;
  pthread_cond_t changed;
  Job *first, *last;
  int waiting;  // jobs
  int threads, idle;
} helpers = {.lock = PTHREAD_MUTEX_INITIALIZER, .changed = PTHREAD_COND_INITIALIZER};

static void *help(void *unused) {
  pthread_mutex_lock(&helpers.lock);
  for (;;) {
    while (helpers.first == NULL) {
      helpers.idle++;
      pthread_cond_wait(&helpers.changed, &helpers.lock);
      helpers.idle--;
    }
    Job *job = helpers.first;
    helpers.first = job->next;
    helpers.waiting--;
    pthread_mutex_unlock(&helpers.lock);
    // The job is on the stack of the fiber, which can end as soon as it wakes.
    Fiber *fiber = job->fiber;
    job->work(job->data);
    if (fiber != NULL) wake(fiber);
    pthread_mutex_lock(&helpers.lock);
  }
  return unused;
}

// The job must stay where it is until its work is done.
static void start_job(Job *job) {
  pthread_mutex_lock(&helpers.lock);
  if (helpers.first == NULL) helpers.first = job;
  else helpers.last->next = job;
  helpers.last = job;
  helpers.waiting++;
  // An idle thread that was called for another job still counts as idle until it runs.
  bool needs_thread = helpers.waiting > helpers.idle && helpers.threads < 64;
  if (needs_thread) helpers.threads++;
  pthread_cond_signal(&helpers.changed);
  pthread_mutex_unlock(&helpers.lock);
  if (needs_thread) {
    pthread_t thread;
    if (pthread_create(&thread, NULL, help, NULL) != 0) jez_stop("the system has no more threads", 30);
    pthread_detach(thread);
  }
}

// Calls a function that can take long and doesn't use the thread's data. Cancelling doesn't end it.
static void block(void (*work)(void *), void *data) {
  Worker *worker = own->worker;
  // With a lock, nothing else can run on this thread, because it could need the lock.
  if (worker == NULL || worker->current == &pool.main || own->locks > 0) {
    work(data);
    return;
  }
  Job job = {work, data, worker->current, NULL};
  start_job(&job);
  leave(worker, 0);
}

// What several threads know about a `Future`. It lies in an array of 'library.jez'.
typedef struct {
  _Atomic int64_t status;
  int64_t is_marked;  // as cancelled. This and the rest need a lock.
  Fiber *fiber;       // while it works
  struct Waiting *waiting;
} State;

enum { RUNS = 0, DONE = 1, CANCELLED = 2, STUCK = 3 };

typedef struct Waiting {
  Fiber *fiber;
  struct Waiting *next;
  bool is_listed;
} Waiting;

// Each lock is for the states at some addresses.
#define STATE_LOCKS 64
static pthread_mutex_t state_locks[STATE_LOCKS];

static State *state_of(Array *array) { return (State *)(array + 1); }

static pthread_mutex_t *lock_of(State *state) { return &state_locks[((uintptr_t)state >> 4) * 0x9E3779B97F4A7C15 >> 58]; }

static void remove_waiting(Waiting **place, Waiting *waiting) {
  if (!waiting->is_listed) return;
  while (*place != waiting) place = &(*place)->next;
  *place = waiting->next;
  waiting->is_listed = false;
}

// Tells all that wait. Needs the lock.
static void set_status(State *state, int64_t status) {
  state->fiber = NULL;
  state->status = status;
  while (state->waiting != NULL) {
    // It is on the stack of the fiber, which first needs the lock when it wakes.
    Waiting *waiting = state->waiting;
    remove_waiting(&state->waiting, waiting);
    wake_waiting(waiting->fiber);
  }
}

static void begin_work(Fiber *fiber) {
  State *state = state_of(fiber->state);
  pthread_mutex_lock(lock_of(state));
  state->fiber = fiber;
  if (state->is_marked) fiber->is_marked = true;
  pthread_mutex_unlock(lock_of(state));
}

static void end_work(Fiber *fiber) {
  State *state = state_of(fiber->state);
  if (state->status == RUNS) {
    pthread_mutex_lock(lock_of(state));
    set_status(state, CANCELLED);
    pthread_mutex_unlock(lock_of(state));
    // It can have ended in the middle of a text.
    own->is_capturing = false;
    own->captured_start = own->captured_length = 0;
  }
  if (jez_drop_shared(fiber->state)) jez_release_sized(fiber->state, (int64_t)sizeof(Array) + fiber->state->capacity * 8);
}

// Workers

static Task pop_task(Worker *worker, bool newest) {
  Task task = {NULL, NULL};
  pthread_mutex_lock(&worker->lock);
  if (worker->count > 0) {
    int64_t at = newest ? worker->first + worker->count - 1 : worker->first++;
    task = worker->tasks[at & (worker->capacity - 1)];
    worker->count--;
  }
  pthread_mutex_unlock(&worker->lock);
  return task;
}

// The oldest task of another worker, which often is the largest one.
static Task steal(Worker *worker) {
  int self = (int)(worker - pool.workers);
  for (int i = 1; i < pool.count; i++) {
    Worker *other = &pool.workers[(self + i) % pool.count];
    if (other->count == 0) continue;
    Task task = pop_task(other, false);
    if (task.task != NULL) return task;
  }
  return (Task){NULL, NULL};
}

static void set_idle(Worker *worker, bool is_idle) {
  pthread_mutex_lock(&pool.idle_lock);
  if (is_idle && !worker->is_idle) {
    worker->next_idle = pool.idle;
    pool.idle = worker;
    pool.idle_count++;
  } else if (!is_idle && worker->is_idle) {
    Worker **place = &pool.idle;
    while (*place != worker) place = &(*place)->next_idle;
    *place = worker->next_idle;
    pool.idle_count--;
  }
  worker->is_idle = is_idle;
  pthread_mutex_unlock(&pool.idle_lock);
}

static void call_worker(Worker *worker) {
  pthread_mutex_lock(&worker->lock);
  worker->is_called = true;
  ring(worker);
  pthread_mutex_unlock(&worker->lock);
}

// Wakes a worker for a new task. The addition of 0 makes sure that either this
// sees the idle worker, or that the worker sees the task when it looks again.
static void call_idle(void) {
  if (atomic_fetch_add(&pool.idle_count, 0) == 0) return;
  pthread_mutex_lock(&pool.idle_lock);
  Worker *worker = pool.idle;
  if (worker != NULL) {
    pool.idle = worker->next_idle;
    worker->is_idle = false;
    pool.idle_count--;
  }
  pthread_mutex_unlock(&pool.idle_lock);
  if (worker != NULL) call_worker(worker);
}

static void *work(void *data) {
  Worker *worker = data;
  jez_enter_thread();
  own->worker = worker;
#ifdef JEZ_FINDS_RACES
  worker->race_fiber = __tsan_get_current_fiber();
#endif
  for (;;) {
    if (pool.cancels_all && !worker->has_called_all) {
      worker->has_called_all = true;
      for (Fiber *fiber = worker->newest; fiber != NULL; fiber = fiber->older) wake_waiting(fiber);
    }
    if (worker->sleeping_count > 0) {
      int64_t now = clock_steady();
      while (worker->sleeping_count > 0 && worker->sleeping[0]->wakes_at <= now) {
        Fiber *fiber = worker->sleeping[0];
        remove_sleeping(worker, fiber);
        wake_waiting(fiber);
      }
    }
    pthread_mutex_lock(&worker->lock);
    Fiber *ready = pop_ready(worker);
    pthread_mutex_unlock(&worker->lock);
    // Sockets also get their turn while there is always something else to do.
    if (worker->has_poll && (ready == NULL || ++worker->runs % 64 == 0)) {
      look_at_poll(worker, 0);
      if (ready == NULL) {
        pthread_mutex_lock(&worker->lock);
        ready = pop_ready(worker);
        pthread_mutex_unlock(&worker->lock);
      }
    }
    if (ready != NULL) {
      run(worker, ready);
      continue;
    }
    Task task = pop_task(worker, true);
    if (task.task == NULL) task = steal(worker);
    // Work often comes in short intervals, and sleeping takes longer than looking again.
    for (int i = 0; task.task == NULL && i < 50 && worker->sleeping_count == 0; i++) {
      sched_yield();
      task = steal(worker);
    }
    if (task.task == NULL) {
      set_idle(worker, true);
      task = steal(worker);
      if (task.task == NULL) {
        pthread_mutex_lock(&worker->lock);
        if (worker->ready == NULL && !worker->is_called && !pool.ends) {
          rest(worker, worker->sleeping_count > 0 ? worker->sleeping[0]->wakes_at : 0);
        }
        worker->is_called = false;
        pthread_mutex_unlock(&worker->lock);
      }
      set_idle(worker, false);
      if (task.task == NULL) {
        if (pool.ends) break;
        continue;
      }
    }
    run(worker, new_fiber(worker, task));
  }
  while (worker->unused != NULL) {
    Fiber *fiber = worker->unused;
    worker->unused = fiber->next;
    munmap(fiber->stack, STACK_BYTES);
  }
  jez_leave_thread();
  return NULL;
}

// `JEZ_WORKERS` is for tests.
static int count_workers(void) {
  const char *chosen = getenv("JEZ_WORKERS");
  long cores = chosen != NULL ? atol(chosen) : sysconf(_SC_NPROCESSORS_ONLN);
  return cores < 1 ? 1 : cores > 1024 ? 1024 : (int)cores;
}

static void start_workers(void) {
  pool.count = 1 + count_workers();
  pool.workers = calloc((size_t)pool.count, sizeof(Worker));
  if (pool.workers == NULL) out_of_memory();
  pthread_condattr_t attributes;
  pthread_condattr_init(&attributes);
#ifndef __APPLE__
  pthread_condattr_setclock(&attributes, CLOCK_MONOTONIC);
#endif
  for (int i = 0; i < pool.count; i++) {
    pthread_mutex_init(&pool.workers[i].lock, NULL);
    pthread_cond_init(&pool.workers[i].changed, &attributes);
  }
  pthread_condattr_destroy(&attributes);
  for (int i = 0; i < STATE_LOCKS; i++) pthread_mutex_init(&state_locks[i], NULL);
  pool.main.worker = &pool.workers[0];
  pool.main.place = -1;
  const char *cancels_at = getenv("JEZ_CANCEL_AT");
  if (cancels_at != NULL) pool.cancels_at = atoll(cancels_at);
  pool.workers[0].current = &pool.main;
  pool.counts = ACTIVE;
  own->worker = &pool.workers[0];
  for (int i = 1; i < pool.count; i++)
    if (pthread_create(&pool.workers[i].thread, NULL, work, &pool.workers[i]) != 0) jez_stop("the system has no more threads", 30);
}

static void count_end(void) {
  int64_t before = atomic_fetch_sub(&pool.counts, ACTIVE + 1);
  if ((int32_t)before == 1) {
    pthread_mutex_lock(&pool.end_lock);
    if (pool.main_waits) {
      pool.main_waits = false;
      wake_waiting(&pool.main);
    }
    pthread_mutex_unlock(&pool.end_lock);
  }
  if (before < 2 * ACTIVE) end_stuck();
}

static void end_fiber(Worker *worker) {
  count_end();
  worker->finished = worker->current;
  leave_fiber(worker, worker->current);
}

// Cancels all work that is left, waits until it has ended, and then ends the threads.
static void end_workers(void) {
  pool.cancels_all = true;
  for (int i = 1; i < pool.count; i++) call_worker(&pool.workers[i]);
  pthread_mutex_lock(&pool.end_lock);
  bool has_to_wait = (int32_t)pool.counts > 0;
  if (has_to_wait) begin_wait(&pool.main, false);
  pool.main_waits = has_to_wait;
  pthread_mutex_unlock(&pool.end_lock);
  if (has_to_wait) wait_for_call(&pool.workers[0], 0);
  pool.ends = true;
  for (int i = 1; i < pool.count; i++) call_worker(&pool.workers[i]);
  for (int i = 1; i < pool.count; i++) {
    pthread_join(pool.workers[i].thread, NULL);
    free(pool.workers[i].sleeping);
    free(pool.workers[i].tasks);
  }
  for (int i = 0; i < pool.count; i++) {
    if (!pool.workers[i].has_files) continue;
    close(pool.workers[i].poll);
    if (pool.workers[i].bell >= 0) close(pool.workers[i].bell);
  }
  free(pool.workers[0].tasks);
  free(pool.workers);
  own->worker = NULL;
}

// Runs the program's `main`. The tests have another one, which runs it in many threads.
__attribute__((weak)) int32_t jez_run(int32_t (*body)(void)) {
  int32_t status = body();
  if (pool.workers != NULL) end_workers();
  return status;
}

// What the compiler's code and 'library.jez' call.

// Takes over both.
void jez_future_start(void *task, Array *state) {
  if (pool.workers == NULL) start_workers();
  pool.counts += ACTIVE + 1;
  Worker *worker = own->worker;
  pthread_mutex_lock(&worker->lock);
  if (worker->count == worker->capacity) {
    int64_t capacity = worker->capacity == 0 ? 64 : worker->capacity * 2;
    Task *tasks = malloc((size_t)capacity * sizeof(Task));
    if (tasks == NULL) out_of_memory();
    for (int64_t i = 0; i < worker->count; i++) tasks[i] = worker->tasks[(worker->first + i) & (worker->capacity - 1)];
    free(worker->tasks);
    worker->tasks = tasks;
    worker->capacity = capacity;
    worker->first = 0;
  }
  worker->tasks[(worker->first + worker->count) & (worker->capacity - 1)] = (Task){task, state};
  worker->count++;
  pthread_mutex_unlock(&worker->lock);
  call_idle();
}

// After `main`, everything is cancelled. If a fiber can't be left early, there is
// nothing that it could go on with, so it stays here while the program ends.
static void stay_until_end(Worker *worker) {
  Fiber *fiber = worker->current;
  if (fiber == &pool.main || fiber->held == 0 || !pool.cancels_all) return;
  count_end();
  for (;;) leave(worker, 0);
}

// Waits until the status changes, or until `end` if that isn't 0. It can return too early.
static void wait_for_status(State *state, int64_t end) {
  Worker *worker = own->worker;
  Waiting waiting = {worker->current, NULL, true};
  begin_wait(worker->current, end == 0);
  pthread_mutex_lock(lock_of(state));
  if (state->status == RUNS) {
    waiting.next = state->waiting;
    state->waiting = &waiting;
    pthread_mutex_unlock(lock_of(state));
    wait_for_call(worker, end);
    pthread_mutex_lock(lock_of(state));
    remove_waiting(&state->waiting, &waiting);
    pthread_mutex_unlock(lock_of(state));
  } else {
    pthread_mutex_unlock(lock_of(state));
    end_wait_early(worker);
  }
}

static int32_t status_for(Fiber *fiber, State *state) {
  return state->status == RUNS && is_stuck(fiber) ? STUCK : (int32_t)state->status;
}

// Waits for a result, or for this time if it isn't negative. Returns the status.
int32_t jez_future_wait(Array *array, int64_t seconds, int32_t nanoseconds) {
  State *state = state_of(array);
  if (state->status == DONE) return DONE;
  if (own->worker == NULL) return wait_alone(seconds, nanoseconds);
  Fiber *fiber = own->worker->current;
  int64_t end = seconds < 0 ? 0 : time_after(seconds, nanoseconds);
  while (state->status == RUNS && !is_cancelled(fiber) && !is_stuck(fiber) && (end == 0 || clock_steady() < end)) wait_for_status(state, end);
  if (state->status == CANCELLED) stay_until_end(own->worker);
  return status_for(fiber, state);
}

void jez_future_finish(Array *array) {
  State *state = state_of(array);
  pthread_mutex_lock(lock_of(state));
  set_status(state, DONE);
  pthread_mutex_unlock(lock_of(state));
}

// The compiler's code also calls this when it frees a `Future`.
void jez_future_cancel(Array *array) {
  State *state = state_of(array);
  if (state->status != RUNS) return;
  pthread_mutex_lock(lock_of(state));
  if (state->status == RUNS && !state->is_marked) {
    state->is_marked = true;
    if (state->fiber != NULL) {
      state->fiber->is_marked = true;
      wake_waiting(state->fiber);
    }
  }
  pthread_mutex_unlock(lock_of(state));
}

// The compiler's code asks for the mark after this, as after all functions that can wait.
void jez_future_check(void) {}

bool jez_is_cancelled(void) {
  Worker *worker = own->worker;
#ifdef JEZ_CHECK_MEMORY
  // For tests: cancels everything when this is called for the time in JEZ_CANCEL_AT.
  static _Atomic int64_t calls = 0;
  if (worker != NULL && worker->current != &pool.main && pool.cancels_at != 0 && ++calls == pool.cancels_at) {
    pool.cancels_all = true;
    for (int i = 1; i < pool.count; i++) call_worker(&pool.workers[i]);
  }
#endif
  if (worker == NULL) return false;
  if (worker->current->goes_on) {
    worker->current->goes_on = false;
    return false;
  }
  return is_cancelled(worker->current);
}

// Between these two, the fiber goes on as if nothing had cancelled it.
void jez_hold_cancel(void) {
  Worker *worker = own->worker;
  if (worker != NULL) worker->current->held++;
}

void jez_release_cancel(void) {
  Worker *worker = own->worker;
  if (worker != NULL && worker->current->held > 0) worker->current->held--;
}

#else

static void block(void (*work)(void *), void *data) { work(data); }

#endif

// The lock of a `Shared`, in an array of 'library.jez'. Its data is counted like
// that of one thread, because only the thread that has the lock uses it.

typedef struct {
  Own *_Atomic owner;
#ifdef JEZ_THREADS
  pthread_mutex_t mutex;
#endif
} Lock;

_Static_assert(sizeof(Lock) <= 10 * 8, "'library.jez' has too little room for a lock");

static Lock *lock_in(Array *array) { return (Lock *)(array + 1); }

void jez_lock_make(Array *array) {
#ifdef JEZ_THREADS
  if (pthread_mutex_init(&lock_in(array)->mutex, NULL) != 0) out_of_memory();
#else
  (void)array;
#endif
}

// Returns false if this thread already has the lock.
bool jez_lock_take(Array *array) {
  Lock *lock = lock_in(array);
  Own *mine = own;
  if (atomic_load_explicit(&lock->owner, memory_order_relaxed) == mine) return false;
#ifdef JEZ_THREADS
  pthread_mutex_lock(&lock->mutex);
#endif
  atomic_store_explicit(&lock->owner, mine, memory_order_relaxed);
  mine->locks++;
  return true;
}

void jez_lock_give(Array *array) {
  Lock *lock = lock_in(array);
  Own *mine = own;
  mine->locks--;
  atomic_store_explicit(&lock->owner, NULL, memory_order_relaxed);
#ifdef JEZ_THREADS
  pthread_mutex_unlock(&lock->mutex);
#endif
}

// What a `Channel` needs to know, in an array of 'library.jez', which has the values.

typedef struct {
  int64_t size, first, count;
  bool is_closed;
#ifdef JEZ_THREADS
  pthread_mutex_t mutex;  // for all of this and the values
  Waiting *senders, *receivers;  // the first one has waited longest
#endif
} Channel;

_Static_assert(sizeof(Channel) <= 16 * 8, "'library.jez' has too little room for a channel");

static Channel *channel_in(Array *array) { return (Channel *)(array + 1); }

static bool can_use(Channel *channel, bool sends) {
  return channel->is_closed || (sends ? channel->count < channel->size : channel->count > 0);
}

#ifdef JEZ_THREADS
static void lock_channel(Channel *channel) { pthread_mutex_lock(&channel->mutex); }
static void unlock_channel(Channel *channel) { pthread_mutex_unlock(&channel->mutex); }

// Wakes the fiber that has waited longest. Needs the lock.
static void wake_first(Waiting **list) {
  Waiting *waiting = *list;
  if (waiting == NULL) return;
  // It is on the stack of the fiber, which first needs the lock when it wakes.
  Fiber *fiber = waiting->fiber;
  remove_waiting(list, waiting);
  wake_waiting(fiber);
}

static void add_last(Waiting **list, Waiting *waiting) {
  while (*list != NULL) list = &(*list)->next;
  waiting->next = NULL;
  waiting->is_listed = true;
  *list = waiting;
}
#else
static void lock_channel(Channel *channel) { (void)channel; }
static void unlock_channel(Channel *channel) { (void)channel; }
#endif

void jez_channel_make(Array *array, int32_t size) {
  Channel *channel = channel_in(array);
  channel->size = size;
#ifdef JEZ_THREADS
  if (pthread_mutex_init(&channel->mutex, NULL) != 0) out_of_memory();
#endif
}

// Waits until a value fits in, or until there is one. Another fiber can still be
// faster. Returns false if that will never happen, because everything waits.
bool jez_channel_wait(Array *array, bool sends) {
  Channel *channel = channel_in(array);
  bool is_possible = true;
  lock_channel(channel);
#ifdef JEZ_THREADS
  Worker *worker = own->worker;
  if (worker == NULL) is_possible = can_use(channel, sends);
  else {
    Fiber *fiber = worker->current;
    Waiting **list = sends ? &channel->senders : &channel->receivers;
    Waiting waiting = {fiber, NULL, false};
    while (!can_use(channel, sends) && !is_cancelled(fiber) && !is_stuck(fiber)) {
      if (!waiting.is_listed) add_last(list, &waiting);
      begin_wait(fiber, true);
      unlock_channel(channel);
      wait_for_call(worker, 0);
      if (fiber->held > 0 && pool.cancels_all) {
        lock_channel(channel);
        remove_waiting(list, &waiting);
        unlock_channel(channel);
        stay_until_end(worker);
      }
      lock_channel(channel);
    }
    remove_waiting(list, &waiting);
    is_possible = !is_stuck(fiber) || can_use(channel, sends);
    // Something may have woken this one for a value that it doesn't take any more.
    if (is_cancelled(fiber)) {
      if (can_use(channel, sends)) wake_first(list);
    } else if (fiber != &pool.main && fiber->held == 0) {
      // Being cancelled right now must not lose a call either. So the compiler's
      // code, which asks for that next, only hears of it the next time.
      fiber->goes_on = true;
    }
  }
#else
  is_possible = can_use(channel, sends);
#endif
  unlock_channel(channel);
  return is_possible;
}

// Returns the place for the next value, or of the one to take. After that, only
// this thread can use the channel until it calls `jez_channel_end`. There is no
// place if the result is -1, and there never will be if it is -2.
int32_t jez_channel_begin(Array *array, bool sends) {
  Channel *channel = channel_in(array);
  lock_channel(channel);
  if (sends ? !channel->is_closed && channel->count < channel->size : channel->count > 0) {
    // Starting again at 0 needs less memory.
    if (channel->count == 0) channel->first = 0;
    return (int32_t)(sends ? (channel->first + channel->count) % channel->size : channel->first);
  }
  int32_t result = channel->is_closed ? -2 : -1;
  unlock_channel(channel);
  return result;
}

void jez_channel_end(Array *array, bool sends) {
  Channel *channel = channel_in(array);
  if (sends) channel->count++;
  else {
    channel->first = (channel->first + 1) % channel->size;
    channel->count--;
  }
#ifdef JEZ_THREADS
  wake_first(sends ? &channel->receivers : &channel->senders);
#endif
  unlock_channel(channel);
}

void jez_channel_close(Array *array) {
  Channel *channel = channel_in(array);
  lock_channel(channel);
  channel->is_closed = true;
#ifdef JEZ_THREADS
  while (channel->senders != NULL) wake_first(&channel->senders);
  while (channel->receivers != NULL) wake_first(&channel->receivers);
#endif
  unlock_channel(channel);
}

// For parallel collections and datasets

int64_t jez_parallel_clock(void) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return (int64_t)now.tv_sec * 1000000000 + now.tv_nsec;
}

int32_t jez_parallel_threads(void) {
#ifdef JEZ_THREADS
  // With a lock, this thread must not wait for others, because they could need it.
  if (own->locks > 0) return 1;
  return pool.workers != NULL ? pool.count - 1 : count_workers();
#else
  return 1;
#endif
}

// How many parts have been given out before, and how many have ended.
int32_t jez_parallel_next(Array *counts) { return (int32_t)atomic_fetch_add(&((_Atomic int64_t *)(counts + 1))[0], 1); }
int32_t jez_parallel_end(Array *counts) { return (int32_t)atomic_fetch_add(&((_Atomic int64_t *)(counts + 1))[1], 1) + 1; }

#ifdef JEZ_THREADS
void jez_parallel_start(void *task, Array *state) { jez_future_start(task, state); }

// Like `jez_future_check`.
void jez_parallel_check(void) {}

// Waits until all parts have ended. After `main`, the ones that take parts are
// cancelled, and if they `can_wait`, that can be in the middle of a part.
int32_t jez_parallel_wait(Array *array, bool can_wait) {
  State *state = state_of(array);
  Fiber *fiber = own->worker->current;
  while (state->status == RUNS && !is_cancelled(fiber) && !is_stuck(fiber)) {
    if (can_wait) stay_until_end(own->worker);
    wait_for_status(state, 0);
  }
  return status_for(fiber, state);
}
#else
// A type can have room for a `Future` in a program that never starts one.
void jez_future_cancel(Array *array) { (void)array; }

// The same goes for something that others could wait for, such as a `Topic`. Only this thread
// could finish it, so whoever waits without a limit is stuck.
void jez_future_finish(Array *array) { *(int64_t *)(array + 1) = 1; }

int32_t jez_future_wait(Array *array, int64_t seconds, int32_t nanoseconds) {
  if (*(int64_t *)(array + 1) == 1) return 1;
  return wait_alone(seconds, nanoseconds);
}
#endif

// Whether only one place refers to this. Then whoever else had it is gone.
bool jez_is_alone(const Array *array) {
#ifdef JEZ_THREADS
  int32_t references = __atomic_load_n(&array->references, __ATOMIC_ACQUIRE);
#else
  int32_t references = array->references;
#endif
  return references == 1 || references == -1;
}

// The same for an element of an array, which takes no reference of its own to look at it.
bool jez_is_alone_at(const Array *all, int32_t index) { return jez_is_alone(((Array *const *)(all + 1))[index]); }
