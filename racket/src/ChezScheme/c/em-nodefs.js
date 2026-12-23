// With `--emnodefs`, added to the output via `--pre-js` to make the
// host filesystem available when running "scheme.js" in Node, which
// is useful for running tests. Each top-level directory of the host
// filesystem is mounted at the same path (except "/dev" and "/proc"),
// the current directory starts as the host's current directory and
// stays in sync with it (so that a subprocess started with `system`
// starts in the current directory), and environment variables are
// copied from the host (except "SCHEMEHEAPDIRS", since boot files are
// embedded). In a browser, this code has no effect.

if (ENVIRONMENT_IS_NODE
    && !(typeof ENVIRONMENT_IS_PTHREAD !== "undefined" && ENVIRONMENT_IS_PTHREAD)) {
  Module["preRun"] = [].concat(Module["preRun"] || [], () => {
    const fs = require("fs");
    for (const name of fs.readdirSync("/")) {
      if (name === "dev" || name === "proc") continue;
      const path = "/" + name;
      let isDir = false;
      try { isDir = fs.statSync(path).isDirectory(); } catch (e) { }
      if (!isDir) continue;
      try {
        if (!FS.analyzePath(path).exists) FS.mkdir(path);
        FS.mount(NODEFS, { root: path }, path);
      } catch (e) {
        err("em-nodefs: cannot mount " + path + ": " + e);
      }
    }
    try { FS.chdir(process.cwd()); } catch (e) { }
    const chdir = FS.chdir;
    FS.chdir = (path) => {
      chdir(path);
      try { process.chdir(FS.cwd()); } catch (e) { }
    };
    for (const [k, v] of Object.entries(process.env))
      if (k !== "SCHEMEHEAPDIRS") ENV[k] = v;
  });
}
