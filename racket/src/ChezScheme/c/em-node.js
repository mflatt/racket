// Console support for running "scheme.js" in Node, added to the output via
// `--pre-js`. See "em-console.c" for the protocol.
//
// Emscripten's default input for Node performs a synchronous read on
// `process.stdin.fd`, but Node puts a terminal in nonblocking mode, so that
// read fails when no input is ready. Its default output holds a prompt until
// a newline is printed.

if (ENVIRONMENT_IS_NODE
    && !(typeof ENVIRONMENT_IS_PTHREAD !== "undefined" && ENVIRONMENT_IS_PTHREAD)
    && !Module["consoleRead"]) {
  const fs = require("fs");
  const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

  const isTTY = require("tty").isatty(0);
  const empty = new Uint8Array(0);

  let input = null; // stream, created on demand
  let ready = null; // bytes that have been received but not consumed; empty for EOF
  let error = null;
  let wake = null;  // called when `ready` or `error` is set

  const openInput = () => {
    // EOF from a terminal is not permanent, but it ends a stream, so
    // a terminal may need a new stream
    input = isTTY ? new (require("tty").ReadStream)(0) : process.stdin;
    const receive = (bytes) => {
      input.pause();
      ready = (ready && bytes.length > 0) ? Buffer.concat([ready, bytes]) : (ready ?? bytes);
      wake?.();
    };
    input.on("data", receive);
    input.on("end", () => {
      receive(empty);
      input = isTTY ? null : { resume() { ready ??= empty; wake?.(); }, pause() { } };
    });
    input.on("error", (e) => { error = e; wake?.(); });
  };

  Module["consoleRead"] = async (n, nonblocking) => {
    if (!ready) {
      if (!input) openInput();
      const arrived = new Promise((resolve) => { wake = resolve; });
      input.ref?.();
      input.resume();
      // When polling, give the event loop a little time to find input
      await (nonblocking ? Promise.race([arrived, sleep(10)]) : arrived);
      wake = null;
      input?.pause();
      input?.unref?.(); // otherwise, an open stream would prevent exit
      if (error) throw error;
      if (!ready) return null;
    }
    const bytes = ready.subarray(0, n);
    ready = (n < ready.length) ? ready.subarray(n) : null;
    return bytes;
  };

  Module["consoleWrite"] = (fd, bytes) => {
    // Returns true if all bytes are written, false if writing must wait
    const write = () => {
      try {
        while (bytes.length > 0)
          bytes = bytes.subarray(fs.writeSync(fd, bytes));
      } catch (e) {
        if (e.code === "EPIPE") process.exit(1); // like SIGPIPE
        if (e.code !== "EAGAIN") throw e;
        return false;
      }
      return true;
    };
    if (!write())
      return (async () => { do { await sleep(5); } while (!write()); })();
  };
}
