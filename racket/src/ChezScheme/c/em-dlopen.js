// Replacement for part of Emscripten's dynamic-linking library, added via
// `--js-library` when configured with `--emdlopen`.
//
// When JSPI or Asyncify is enabled, Emscripten's `dlopen` suspends to load a
// library asynchronously. That doesn't work in some contexts:
//
//  * A new thread loads existing libraries before its start function is called,
//    and JSPI cannot suspend at that point.
//
//  * JSPI cannot suspend when JavaScript frames are on the stack, which is the
//    case for a callable that is called through libffi, or when the main thread
//    runs a function that is proxied from another thread (see "foreign.c").
//
// Also, a library that fails to load would trigger a JavaScript exception
// instead of an error result from `dlopen`. Synchronous loading avoids all of
// those problems. It's allowed in Node and in a web worker, but a browser may
// disallow it for a large library in a page's main thread.

addToLibrary({
  _dlopen_js__deps: ['$dlopenInternal', '$LDSO'],
  _dlopen_js__async: false,
  _dlopen_js: (handle) => {
    // The `twasm32` executable is linked with `--wrap=pthread_create`, but that
    // applies only to references within the executable, so redirect references
    // in a library
    var wrap_pthread_create = wasmExports['__wrap_pthread_create'];
    if (wrap_pthread_create) wasmImports['pthread_create'] = wrap_pthread_create;

    var result = dlopenInternal(handle, { loadAsync: false });
    if (!result) {
      // Clean up after an error; otherwise, trying again with the same
      // path would appear to succeed
      for (var name in LDSO.loadedLibsByName) {
        if (LDSO.loadedLibsByName[name].exports === 'loading')
          delete LDSO.loadedLibsByName[name];
      }
      delete LDSO.loadedLibsByHandle[handle];
    }
    return result;
  },
});
