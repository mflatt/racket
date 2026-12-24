/* Console and sleep support for an Emscripten build of Racket. This
   file is linked only into the "racket" executable, using `--wrap` for
   the linker (see `em-wrapped` in "build.zuo") to intercept calls.

   The JavaScript side is provided by the same "em-node.js" and
   "em-page.html" that Chez Scheme uses, and the protocol for
   `Module.consoleRead` and `Module.consoleWrite` is described in
   "../../ChezScheme/c/em-console.c". The way that the protocol is used
   here is different, however, for two reasons:

    * Racket has its own thread scheduler, so waiting for input must
      not prevent other Racket threads from running.

    * Waiting for JavaScript events requires suspending the WebAssembly
      stack via JSPI, and that's not possible when there are JavaScript
      frames on the stack. A foreign call that uses libffi has a
      JavaScript frame, and most rktio calls (including reads and
      `rktio_sleep`) use libffi. Only calls that match one of the
      prototypes listed for pb in "../../ChezScheme/s/cmacros.ss" avoid
      libffi.

      Only a pb build uses libffi. A foreign call in a wasm32 build
      doesn't have a JavaScript frame, but using the same strategy for
      both keeps things simpler.

   So, `read`, `write`, and `poll` never wait. A `poll` that should
   wait instead just records what to wait for, and then the actual wait
   happens in `rktio_poll_os_signal`, whose prototype doesn't need
   libffi, and which Racket's scheduler calls every time that it checks
   for events, including just after sleeping. The scheduler tolerates a
   sleep that ends early, so deferring the wait is ok. When there's
   nothing to wait for, `rktio_poll_os_signal` periodically gives
   JavaScript a chance to handle events.

   The strategy is different when threads are enabled; see "Threaded
   variant" below. */

#include <unistd.h>
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <pthread.h>
#include <time.h>
#include <stdlib.h>
#include <string.h>
#include <emscripten.h>
#include "rktio.h"

#define CONSOLE_WOULD_BLOCK  -1
#define CONSOLE_USE_DEFAULT  -2

/* How long to run before letting JavaScript handle events: */
#define YIELD_INTERVAL_MSECS  50
/* How often to check file descriptors that are not the console, since
   there's no general way to be notified: */
#define RECHECK_INTERVAL_MSECS  20

#ifdef __EMSCRIPTEN_PTHREADS__

/*========================================================================*/
/* Threaded variant                                                       */
/*========================================================================*/

/* When threads are enabled, the program is linked with
   `PROXY_TO_PTHREAD`, so even the main Racket thread runs in a worker.
   A worker is allowed to block, so there's no need to suspend via JSPI,
   and `poll` can wait directly. The `consoleRead` and `consoleWrite`
   functions are available only in the runtime's main thread, so they
   are called by proxy. */

static pthread_mutex_t console_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t console_cond = PTHREAD_COND_INITIALIZER;

/* All protected by `console_lock`: */
static char *input = NULL;     /* non-NULL => received */
static int input_len = 0;      /* 0 => EOF */
static int input_pos = 0;
static int reading = 0;        /* is a `consoleRead` in progress? */
static int writing = 0;        /* number of writes that asked to wait */
static int use_default = 0;    /* no `consoleRead`? */

/* The next two functions are called from JavaScript in the runtime's
   main thread. */

EMSCRIPTEN_KEEPALIVE void racket_em_console_received(char *buf, int len) {
  pthread_mutex_lock(&console_lock);
  input = buf;
  input_len = len;
  input_pos = 0;
  reading = 0;
  pthread_cond_broadcast(&console_cond);
  pthread_mutex_unlock(&console_lock);
}

EMSCRIPTEN_KEEPALIVE void racket_em_console_write_pending(int delta) {
  pthread_mutex_lock(&console_lock);
  writing += delta;
  pthread_cond_broadcast(&console_cond);
  pthread_mutex_unlock(&console_lock);
}

/* Call with lock held. Reports whether input is ready, and starts
   reading if not */
static int input_ready() {
  if (use_default) return CONSOLE_USE_DEFAULT;
  if (input) return 1;
  if (!reading) {
    reading = 1;
    MAIN_THREAD_ASYNC_EM_ASM({
      const receive = (bytes) => {
        const buf = _malloc(bytes.length + 1);
        HEAPU8.set(bytes, buf);
        _racket_em_console_received(buf, bytes.length);
      };
      Module["consoleRead"](4096, false).then(receive, (e) => receive(new Uint8Array(0)));
    });
  }
  return 0;
}

static ssize_t console_read(char *buf, size_t n) {
  ssize_t r;

  pthread_mutex_lock(&console_lock);
  r = input_ready();
  if (r == 0)
    r = CONSOLE_WOULD_BLOCK;
  else if (r > 0) {
    r = input_len - input_pos;
    if ((size_t)r > n) r = n;
    memcpy(buf, input + input_pos, r);
    input_pos += r;
    if (input_pos == input_len) {
      free(input);
      input = NULL;
    }
  }
  pthread_mutex_unlock(&console_lock);

  return r;
}

static int output_ready() {
  return !writing;
}

static ssize_t console_write(int fd, const char *buf, size_t n, int nonblocking) {
  pthread_mutex_lock(&console_lock);
  if (nonblocking && writing) {
    pthread_mutex_unlock(&console_lock);
    return CONSOLE_WOULD_BLOCK;
  }
  pthread_mutex_unlock(&console_lock);

  /* Don't hold the lock here, since the main thread may need it */
  return MAIN_THREAD_EM_ASM_INT({
    /* separate declarations, since a comma would end a macro argument */
    const fd = $0;
    const buf = $1;
    const n = $2;
    if (!Module["consoleWrite"]) return -2;
    const state = (Module["consoleState"] = Module["consoleState"] || { writing: null });
    const bytes = HEAPU8.slice(buf, buf + n);
    const wait = (state.writing
                  ? state.writing.then(() => Module["consoleWrite"](fd, bytes))
                  : Module["consoleWrite"](fd, bytes));
    if (wait) {
      _racket_em_console_write_pending(1);
      const writing = wait.then(() => {
        if (state.writing === writing) state.writing = null;
        _racket_em_console_write_pending(-1);
      });
      state.writing = writing;
    }
    return n;
  }, fd, buf, (int)n);
}

static int console_is_terminal(int fd) {
  return MAIN_THREAD_EM_ASM_INT({
    return (!ENVIRONMENT_IS_NODE || require("tty").isatty($0)) ? 1 : 0;
  }, fd);
}

static void console_init() {
  use_default = MAIN_THREAD_EM_ASM_INT({ return Module["consoleRead"] ? 0 : 1; });
}

#else

/*========================================================================*/
/* Non-threaded variant                                                   */
/*========================================================================*/

/* State is in `Module.consoleState`:
     input   - bytes received and not yet consumed, where empty means EOF
     reading - whether a `consoleRead` is in progress
     writing - a promise if `consoleWrite` asked to wait
     wake    - function to end a wait, if any */
EM_JS(void, em_console_init, (void), {
  Module["consoleState"] = { input: null, reading: false, writing: null, wake: null };
});

/* Reports whether input is ready, and starts reading if not */
EM_JS(int, em_console_input_ready, (void), {
  const state = Module["consoleState"];
  if (!Module["consoleRead"]) return -2;
  if (state.input) return 1;
  if (!state.reading) {
    const receive = (bytes) => {
      state.input = bytes;
      state.reading = false;
      state.wake?.();
    };
    state.reading = true;
    Module["consoleRead"](4096, false).then(receive, (e) => receive(new Uint8Array(0)));
  }
  return 0;
});

EM_JS(int, em_console_read, (char *buf, int n), {
  const state = Module["consoleState"];
  if (!Module["consoleRead"]) return -2;
  if (!state.input) return -1;
  const bytes = state.input.subarray(0, n);
  HEAPU8.set(bytes, buf);
  state.input = (bytes.length < state.input.length) ? state.input.subarray(bytes.length) : null;
  return bytes.length;
});

EM_JS(int, em_console_output_ready, (void), {
  return Module["consoleState"].writing ? 0 : 1;
});

EM_JS(int, em_console_write, (int fd, const char *buf, int n, int nonblocking), {
  const state = Module["consoleState"];
  if (!Module["consoleWrite"]) return -2;
  if (state.writing && nonblocking) return -1;
  const bytes = HEAPU8.slice(buf, buf + n);
  const wait = (state.writing
                ? state.writing.then(() => Module["consoleWrite"](fd, bytes))
                : Module["consoleWrite"](fd, bytes));
  if (wait) {
    const writing = wait.then(() => {
      if (state.writing === writing) state.writing = null;
      state.wake?.();
    });
    state.writing = writing;
  }
  return n;
});

EM_JS(int, em_console_is_terminal, (int fd), {
  return (!ENVIRONMENT_IS_NODE || require("tty").isatty(fd)) ? 1 : 0;
});

/* Waits up to `msecs`, but possibly less if there's a console event. A
   negative `msecs` means no limit, and 0 means to just handle events
   that are ready already. */
EM_ASYNC_JS(void, em_console_wait, (double msecs), {
  const state = Module["consoleState"];
  await new Promise((resolve) => {
    if (msecs === 0) {
      if (typeof setImmediate !== "undefined")
        setImmediate(resolve);
      else {
        // unlike `setTimeout`, not subject to a minimum delay
        const channel = new MessageChannel();
        channel.port1.onmessage = () => { channel.port1.close(); resolve(); };
        channel.port2.postMessage(null);
      }
    } else {
      const timer = (msecs > 0) ? setTimeout(resolve, Math.min(msecs, 0x7FFFFFFF)) : null;
      state.wake = () => { if (timer !== null) clearTimeout(timer); resolve(); };
    }
  });
  state.wake = null;
});

#define console_read(buf, n) em_console_read(buf, (int)(n))
#define console_write(fd, buf, n, nonblocking) em_console_write(fd, buf, (int)(n), nonblocking)
#define console_is_terminal(fd) em_console_is_terminal(fd)
#define console_init() em_console_init()
#define input_ready() em_console_input_ready()
#define output_ready() em_console_output_ready()

#endif

/*========================================================================*/
/* Common                                                                 */
/*========================================================================*/

extern ssize_t __real_read(int fd, void *buf, size_t n);
extern ssize_t __real_write(int fd, const void *buf, size_t n);
extern int __real_isatty(int fd);
extern int __real_poll(struct pollfd *fds, nfds_t n, int timeout);

#define IS_OUTPUT(fd) (((fd) == STDOUT_FILENO) || ((fd) == STDERR_FILENO))

ssize_t __wrap_read(int fd, void *buf, size_t n) {
  if (fd == STDIN_FILENO) {
    int r = (int)console_read(buf, n);
    if (r == CONSOLE_WOULD_BLOCK) {
      errno = EAGAIN;
      return -1;
    } else if (r != CONSOLE_USE_DEFAULT)
      return r;
  }
  return __real_read(fd, buf, n);
}

ssize_t __wrap_write(int fd, const void *buf, size_t n) {
  if (IS_OUTPUT(fd)) {
    int r = (int)console_write(fd, buf, n, (fcntl(fd, F_GETFL, 0) & O_NONBLOCK) != 0);
    if (r == CONSOLE_WOULD_BLOCK) {
      errno = EAGAIN;
      return -1;
    } else if (r != CONSOLE_USE_DEFAULT)
      return r;
  }
  return __real_write(fd, buf, n);
}

int __wrap_isatty(int fd) {
  if ((fd == STDIN_FILENO) || IS_OUTPUT(fd))
    return console_is_terminal(fd);
  return __real_isatty(fd);
}

/* Polls without waiting; sets `*_others` if any descriptor is not for
   the console */
static int check_fds(struct pollfd *fds, nfds_t n, int *_others) {
  nfds_t i;
  int count = 0;

  for (i = 0; i < n; i++) {
    int ready = CONSOLE_USE_DEFAULT;

    fds[i].revents = 0;

    if (fds[i].fd == STDIN_FILENO) {
      if (fds[i].events & POLLIN)
        ready = input_ready();
      else
        ready = 0;
      if (ready > 0)
        fds[i].revents = POLLIN;
    } else if (IS_OUTPUT(fds[i].fd)) {
      ready = ((fds[i].events & POLLOUT) && output_ready());
      if (ready)
        fds[i].revents = POLLOUT;
    }

    if (ready == CONSOLE_USE_DEFAULT) {
      *_others = 1;
      ready = __real_poll(&fds[i], 1, 0);
    }

    if (ready > 0)
      count++;
  }

  return count;
}

#ifdef __EMSCRIPTEN_PTHREADS__

int __wrap_poll(struct pollfd *fds, nfds_t n, int timeout) {
  double until = emscripten_get_now() + timeout;
  int r;

  pthread_mutex_lock(&console_lock);
  while (1) {
    int others = 0;
    double msecs = -1;

    r = check_fds(fds, n, &others);
    if ((r != 0) || (timeout == 0))
      break;

    if (timeout > 0) {
      msecs = until - emscripten_get_now();
      if (msecs <= 0)
        break;
    }
    if (others && ((msecs < 0) || (msecs > RECHECK_INTERVAL_MSECS)))
      msecs = RECHECK_INTERVAL_MSECS;

    if (msecs < 0)
      pthread_cond_wait(&console_cond, &console_lock);
    else {
      struct timespec ts;
      long long nsecs;
      clock_gettime(CLOCK_REALTIME, &ts);
      nsecs = ts.tv_nsec + (long long)(msecs * 1000000.0);
      ts.tv_sec += nsecs / 1000000000;
      ts.tv_nsec = nsecs % 1000000000;
      pthread_cond_timedwait(&console_cond, &console_lock, &ts);
    }
  }
  pthread_mutex_unlock(&console_lock);

  return r;
}

#else

extern int __real_rktio_poll_os_signal(rktio_t *rktio);

/* A deferred wait: */
static int waiting = 0;
static struct pollfd *wait_fds = NULL;
static nfds_t wait_count = 0, wait_size = 0;
static double wait_until; /* negative => no limit */

static double last_yield = 0;

int __wrap_poll(struct pollfd *fds, nfds_t n, int timeout) {
  int others = 0, r;

  r = check_fds(fds, n, &others);

  if ((r == 0) && (timeout != 0)) {
    if (n > wait_size) {
      free(wait_fds);
      wait_fds = malloc(n * sizeof(struct pollfd));
      wait_size = n;
    }
    if (n > 0)
      memcpy(wait_fds, fds, n * sizeof(struct pollfd));
    wait_count = n;
    wait_until = ((timeout < 0) ? -1 : (emscripten_get_now() + timeout));
    waiting = 1;
  }

  return r;
}

int __wrap_rktio_poll_os_signal(rktio_t *rktio) {
  double now = emscripten_get_now();

  if (waiting) {
    waiting = 0;
    while (1) {
      int others = 0;
      double msecs = -1;

      if (check_fds(wait_fds, wait_count, &others))
        break;

      if (wait_until >= 0) {
        msecs = wait_until - now;
        if (msecs <= 0)
          break;
      }
      if (others && ((msecs < 0) || (msecs > RECHECK_INTERVAL_MSECS)))
        msecs = RECHECK_INTERVAL_MSECS;

      em_console_wait(msecs);
      now = emscripten_get_now();
    }
    last_yield = now;
  } else if (now - last_yield > YIELD_INTERVAL_MSECS) {
    em_console_wait(0);
    last_yield = emscripten_get_now();
  }

  return __real_rktio_poll_os_signal(rktio);
}

#endif

void racket_em_console_init(void) {
  /* On exit, "em-host.js" waits for pending output. An `atexit`
     callback can't do that, because it has a JavaScript frame. */
  console_init();
}
