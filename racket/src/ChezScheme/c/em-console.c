/* em-console.c
 * Copyright 1984-2026 Cisco Systems, Inc.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

/* Console support for an Emscripten build. This file is linked only
   into the "scheme" executable, and not the kernel library, using
   `-Wl,--wrap=read` and `-Wl,--wrap=write` to intercept access to
   stdin, stdout, and stderr.

   When the JavaScript context provides `Module.consoleRead` and
   `Module.consoleWrite`, then those functions are used. They are
   provided by "em-page.html" for a browser and "em-node.js" for Node.
   Otherwise, and always in threads other than the main one, the
   default Emscripten implementation is used.

   `Module.consoleRead(n, nonblocking)` returns a promise of a
   Uint8Array with at most `n` bytes, where an empty array means EOF,
   or a promise of `null` if `nonblocking` and no input is ready.

   `Module.consoleWrite(fd, bytes)` accepts all of the given bytes. It
   returns a promise if the program should wait before continuing,
   which provides flow control, or `undefined` otherwise.

   Waiting on a promise relies on linking with JSPI or ASYNCIFY. */

#include <unistd.h>
#include <errno.h>
#include <fcntl.h>
#include <emscripten.h>
#include <emscripten/threading.h>

#define CONSOLE_WOULD_BLOCK  -1
#define CONSOLE_USE_DEFAULT  -2
#define CONSOLE_MUST_WAIT    -3

EM_ASYNC_JS(int, em_console_read, (char *buf, int n, int nonblocking), {
  if (!Module["consoleRead"]) return -2;
  const bytes = await Module["consoleRead"](n, !!nonblocking);
  if (bytes === null) return -1;
  HEAPU8.set(bytes, buf);
  return bytes.length;
});

EM_JS(int, em_console_write, (int fd, const char *buf, int n), {
  if (!Module["consoleWrite"]) return -2;
  const wait = Module["consoleWrite"](fd, HEAPU8.slice(buf, buf + n));
  if (!wait) return n;
  Module["consoleWriteWait"] = wait;
  return -3;
});

/* separate from `em_console_write` so that most writes don't suspend */
EM_ASYNC_JS(void, em_console_write_wait, (void), {
  await Module["consoleWriteWait"];
});

extern ssize_t __real_read(int fd, void *buf, size_t n);
extern ssize_t __real_write(int fd, const void *buf, size_t n);

ssize_t __wrap_read(int fd, void *buf, size_t n) {
  if (fd == STDIN_FILENO && emscripten_is_main_runtime_thread()) {
    int r = em_console_read(buf, (int)n, (fcntl(fd, F_GETFL, 0) & O_NONBLOCK) != 0);
    if (r == CONSOLE_WOULD_BLOCK) {
      errno = EAGAIN;
      return -1;
    } else if (r != CONSOLE_USE_DEFAULT)
      return r;
  }
  return __real_read(fd, buf, n);
}

ssize_t __wrap_write(int fd, const void *buf, size_t n) {
  if ((fd == STDOUT_FILENO || fd == STDERR_FILENO)
      && emscripten_is_main_runtime_thread()) {
    int r = em_console_write(fd, buf, (int)n);
    if (r == CONSOLE_MUST_WAIT) {
      em_console_write_wait();
      return n;
    } else if (r != CONSOLE_USE_DEFAULT)
      return r;
  }
  return __real_write(fd, buf, n);
}
