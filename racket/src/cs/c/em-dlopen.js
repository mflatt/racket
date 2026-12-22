// Replacement for part of Emscripten's dynamic-linking library, added via
// `--js-library` when configured with `--enable-emdlopen`.
//
// When JSPI is enabled, Emscripten's `dlopen` suspends to load a library
// asynchronously. That doesn't work when JavaScript frames are on the stack,
// which is the case for a call that uses libffi (see "em-console.c"), and a
// library that fails to load would trigger a JavaScript exception instead of an
// error result from `dlopen`. Synchronous loading avoids both problems. It's
// allowed in Node and in a web worker, and Racket always runs in one of those.

addToLibrary({
  _dlopen_js__deps: ['$dlopenInternal', '$LDSO'],
  _dlopen_js__async: false,
  _dlopen_js: (handle) => {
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
