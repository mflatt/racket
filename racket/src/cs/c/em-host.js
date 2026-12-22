// Host-environment support for running "racket.js" in Node, added to the
// output via `--pre-js` after Chez Scheme's "em-node.js".

if (ENVIRONMENT_IS_NODE) {
  // Make the current directory accessible at the same path, and start there
  (Module["preRun"] ??= []).push(() => {
    const cwd = process.cwd();
    const dir = (process.platform === "win32") ? "/host" : cwd;
    if (dir !== "/") {
      FS.mkdirTree(dir);
      FS.mount(NODEFS, { root: cwd }, dir);
      FS.chdir(dir);
    }
    // Propagate environment variables that configure Racket
    for (const key in process.env)
      if (key.startsWith("PLT")) ENV[key] = process.env[key];
  });

  // Exit explicitly, since a pending read from stdin would otherwise
  // prevent it, but first wait for any pending output
  const onExit = Module["onExit"];
  Module["onExit"] = (status) => {
    const exit = () => {
      const writing = Module["consoleState"]?.writing;
      if (writing)
        writing.then(exit);
      else {
        onExit?.(status);
        process.exit(status);
      }
    };
    exit();
  };
}
