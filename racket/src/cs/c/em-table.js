// Replacement for part of Emscripten's function-table management, added via
// `--js-library` for a pb build that is configured with `--enable-pthread`.
// (For twasm32, Chez Scheme manages callbacks; see "../../ChezScheme/c/pb.c".)
//
// Each thread has its own function table, and a function pointer is an index
// into the table. Emscripten's dynamic linker keeps function pointers
// consistent by making the same additions in the same order to the end of every
// thread's table. Meanwhile, libffi uses `getEmptyTableSlot` for a callback,
// which exists only in the table of the thread that creates it, and so libffi
// would interfere with the dynamic linker. Also, libffi uses `freeTableIndexes`
// when a callback is freed, but that can happen in a different thread than the
// one that created the callback, since any thread can perform a garbage
// collection.
//
// To avoid those problems, use a separate range at the start of the table for
// libffi callbacks. The range is reserved in every thread by linking with
// `-s TABLE_BASE=<n>`, and "em-main.c" allocates slots in that range for all
// threads.

addToLibrary({
  $freeTableIndexes__deps: ['racket_em_free_table_slot'],
  $freeTableIndexes: `{
    push: (index) => _racket_em_free_table_slot(index)
  }`,

  $getEmptyTableSlot__deps: ['racket_em_alloc_table_slot', '$freeTableIndexes'],
  $getEmptyTableSlot: () => {
    var index = _racket_em_alloc_table_slot({{{ TABLE_BASE }}});
    if (!index) abort('too many foreign callbacks');
    return index;
  },

  // Like the original, but always adds to the end of the table
  $addFunctionInternal__deps: ['$convertJsFunctionToWasm', '$getFunctionAddress',
                               '$functionsInTableMap', '$setWasmTableEntry', '$wasmTable'],
  $addFunctionInternal: (func, sig) => {
    var index = getFunctionAddress(func);
    if (index) return index;
    index = wasmTable.grow(1);
    try {
      setWasmTableEntry(index, func);
    } catch (err) {
      if (!(err instanceof TypeError)) throw err;
      setWasmTableEntry(index, convertJsFunctionToWasm(func, sig));
    }
    functionsInTableMap.set(func, index);
    return index;
  },
});
