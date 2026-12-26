#include "system.h"
#ifdef PORTABLE_BYTECODE

#include <string.h>
#include <math.h>

/* Interpreter for portable bytecode. See also "pb.ss", while
   instruction implementations are mostly in "pb.h" */
#include "pb.h"

typedef uptr (*chunk_t)(machine_state *ms, uptr, int);

static chunk_t *chunks;
static int num_chunks;

#ifdef CALL_PBCHUNK_REGISTER
extern void pbchunk_register();
void S_machine_init() { pbchunk_register(); }
#else
# ifndef FEATURE_WINDOWS
void S_machine_init() { }
# endif
#endif

void Sregister_pbchunks(void **add_chunks, int start_index, int end_index) {
  if (num_chunks < end_index) {
    void *new_chunks = malloc(sizeof(void*) * end_index);
    if (chunks) {
      memcpy(new_chunks, chunks, num_chunks * sizeof(void*));
      free(chunks);
    }
    chunks = new_chunks;
    num_chunks = end_index;
  }

  memcpy((void **)chunks + start_index, add_chunks, (end_index - start_index) * sizeof(void*));
}

#if 0
# define TRACE(print, record) print
#elif 0
# define TRACE(print, record) record
static instruction_t *branch_from, *branch_to;
static instruction_t *jump_from, *jump_to;
static instruction_t *interp_from, *interp_to;
static instruction_t *call_from; static void *call_to;
#else
# define TRACE(print, record) /* empty */
#endif

#define COMMON_INSTR(x) x: doi_ ## x(instr); break;

#ifdef WASM32
/* Code compiled directly to Wasm (see "wasm32-gen.ss"): each code
   object has a Wasm function body in place of pb instructions. A
   function is called with the
   machine state, the address of an entry point in its code object,
   and the registers in `WASM32_PARAM_REGS`, whose values in the
   machine state are stale; it returns 0 to return to C, and otherwise
   it transfers control by a tail call. All registers are up-to-date
   in the machine state when a function returns or calls C. */
# include <emscripten.h>
# include <emscripten/stack.h>

# define PARAM_REG_DECL(k) , uptr r ## k
# define PARAM_REG_TYPE(k) , uptr
# define PARAM_REG_ARG(k) , regs[k]
# define PARAM_REG_SAVE(k) regs[k] = r ## k;
typedef uptr (*wasm32_func_t)(machine_state *ms, uptr ip WASM32_PARAM_REGS(PARAM_REG_DECL));

# define WASM32_SUB_BITS 12
# define WASM32_MAX_SLOT (1 << (32 - WASM32_SUB_BITS))
/* The magic number changes with the trailer layout, so that code
   compiled for a different layout is detected */
# define WASM32_MAGIC 0x336D7377 /* "wsm3" */
# define WASM32_OLD_MAGIC2 0x326D7377 /* "wsm2" */
# define WASM32_OLD_MAGIC 0x6D736177 /* "wasm" */

/* Each installed batch of code objects is a module whose functions
   occupy a contiguous range of slots. A module is recorded in the
   registry with the number of its code objects that are not yet
   collected (counting all code objects in the static generation as
   one, which is never collected), and the collector reports through
   `S_wasm32_collect_codes` which of the tracked code objects survive.
   When none of a module's code objects survive, its slots are
   released for reuse. Slots are released per module and not per code
   object, because instantiating a module (as other threads do on
   demand) fills all of its slots. */
typedef struct {
  octet *bytes; /* with threads, kept for other threads; otherwise NULL */
  U32 len, base, count;
  U32 live;
} wasm32_module;

static wasm32_module *registry; /* sorted by base */
static iptr registry_count, registry_alloc;

typedef struct { U32 start, len; } slot_range;
static slot_range *free_slots; /* sorted, and no two are adjacent */
static iptr free_count, free_alloc;

typedef struct { ptr co; U32 slot; } tracked_code;
typedef struct { tracked_code *a; iptr n, alloc; } tracked_list;
static tracked_list tracked[static_generation]; /* by generation */

static iptr stats_released;

/* Returns the index of the module that has `slot`, or -1 */
static iptr find_module(U32 slot) {
  iptr lo = 0, hi = registry_count;
  if (registry_count == 0) return -1;
  while (lo + 1 < hi) {
    iptr mid = (lo + hi) / 2;
    if (registry[mid].base <= slot) lo = mid; else hi = mid;
  }
  if ((slot < registry[lo].base) || (slot >= registry[lo].base + registry[lo].count))
    return -1;
  return lo;
}

static void add_module(wasm32_module *m) {
  iptr i;
  if (registry_count == registry_alloc) {
    registry_alloc = (registry_alloc ? 2 * registry_alloc : 256);
    registry = realloc(registry, registry_alloc * sizeof(wasm32_module));
  }
  for (i = registry_count; (i > 0) && (registry[i-1].base > m->base); i--)
    registry[i] = registry[i-1];
  registry[i] = *m;
  registry_count++;
}

/* Allocates `n` slots from released ones, first fit */
static int take_free_slots(U32 n, U32 *base) {
  iptr i;
  for (i = 0; i < free_count; i++) {
    if (free_slots[i].len >= n) {
      *base = free_slots[i].start;
      free_slots[i].start += n;
      free_slots[i].len -= n;
      if (free_slots[i].len == 0) {
        memmove(free_slots + i, free_slots + i + 1, (free_count - i - 1) * sizeof(slot_range));
        free_count--;
      }
      return 1;
    }
  }
  return 0;
}

static void add_free_slots(U32 start, U32 n) {
  iptr i = 0;
  while ((i < free_count) && (free_slots[i].start < start)) i++;
  if ((i > 0) && (free_slots[i-1].start + free_slots[i-1].len == start)) {
    free_slots[i-1].len += n;
    if ((i < free_count) && (start + n == free_slots[i].start)) {
      free_slots[i-1].len += free_slots[i].len;
      memmove(free_slots + i, free_slots + i + 1, (free_count - i - 1) * sizeof(slot_range));
      free_count--;
    }
  } else if ((i < free_count) && (start + n == free_slots[i].start)) {
    free_slots[i].start = start;
    free_slots[i].len += n;
  } else {
    if (free_count == free_alloc) {
      free_alloc = (free_alloc ? 2 * free_alloc : 64);
      free_slots = realloc(free_slots, free_alloc * sizeof(slot_range));
    }
    memmove(free_slots + i + 1, free_slots + i, (free_count - i) * sizeof(slot_range));
    free_slots[i].start = start;
    free_slots[i].len = n;
    free_count++;
  }
}

static void track_code(tracked_list *l, ptr co, U32 slot) {
  if (l->n == l->alloc) {
    l->alloc = (l->alloc ? 2 * l->alloc : 256);
    l->a = realloc(l->a, l->alloc * sizeof(tracked_code));
  }
  l->a[l->n].co = co;
  l->a[l->n].slot = slot;
  l->n++;
}

# ifdef PTHREADS
/* With threads, each thread has its own function tables, since Wasm
   tables cannot be shared. Compiled code goes in a table separate from
   Emscripten's, and a slot in that table is allocated globally, so a
   dispatch word means the same function in every thread. A module that
   is installed by one thread is recorded in a registry with its bytes,
   and another thread instantiates it on demand: a thread's table is
   grown to cover all allocated slots only when a dispatch finds a slot
   beyond the table's end, and a slot whose module is not yet
   instantiated in the thread holds `stub`, which instantiates it.
   Both `resync` and `stub` return to `S_pb_interp`, which dispatches
   again. */
static s_thread_mutex_t registry_mutex = PTHREAD_MUTEX_INITIALIZER; /* for the registry and globals below, and the pending list */
static U32 next_slot = 1; /* slot 0 is never used */

/* When a module's slots are released, every thread must reset them
   in its own table to `stub` before it runs Scheme code again, so
   that the module's functions can be collected and the slots can be
   reused. Releases happen only during a collection, when no other
   thread is active, and a thread catches up with the log of releases
   when it is activated or reactivated, including after waiting for a
   collection. The log is bounded; a thread that falls behind its
   start resets its whole table. A worker's table outlives a pthread
   (see `wasm32_thread_init`), so the log position is also kept with
   the worker. A thread catches up while it might hold the tc mutex
   (e.g., in a condition wait), and another thread can need the tc
   mutex to allocate while holding the registry mutex, so the log has
   its own mutex. */
static s_thread_mutex_t log_mutex = PTHREAD_MUTEX_INITIALIZER; /* for the log, and never held while acquiring another lock */
static U32 *release_log; /* pairs of base and count */
static U32 log_alloc;
static U32 log_start, log_end; /* sequence numbers of the log's first and next entries */
static __thread U32 log_seen;
# define MAX_LOG_RANGES 65536

static __thread int thread_ready;
static __thread U32 table_size; /* size of this thread's table for compiled code */
/* When linked with `-s TABLE_BASE=<n>`, the slots of Emscripten's table
   from 1 to <n>-1 are initially empty in every thread, and they are
   used for trampolines and callables. Otherwise, those go at the end of
   the table, which is incompatible with dynamic linking, since
   Emscripten expects every thread's table to grow in the same way. */
static U32 reserved_slots; /* 0 => not yet determined, 1 => none */
# define TRAMPOLINE_RESERVED_SLOT 1

static __thread uptr (*trampoline)(machine_state *ms, uptr ip WASM32_PARAM_REGS(PARAM_REG_DECL), U32 slot);

static uptr resync(machine_state *ms, uptr ip WASM32_PARAM_REGS(PARAM_REG_DECL));
static uptr stub(machine_state *ms, uptr ip WASM32_PARAM_REGS(PARAM_REG_DECL));

EM_JS(int, wasm32_find_reserved_slots, (void), {
  var i = 1;
  while (i < wasmTable.length && !wasmTable.get(i)) i++;
  return i;
});

/* Creates the thread's table for compiled code and the trampoline
   that C uses to call into the table, returning the trampoline's
   index in Emscripten's table. Emscripten reuses a worker for a new
   pthread, and the table and trampoline are kept with the worker, so
   that growing Emscripten's table again does not take a slot that is
   allocated to a callable. */
EM_JS(int, wasm32_thread_init, (void *stub, int reserved_slot, int n, int initial_size), {
  if (Module.wasm32Trampoline) return Module.wasm32Trampoline;
  /* module: type 0 for compiled code, which has `n` i32 parameters; type 1 for (func $go (param i32 ... i32) (result i32))
     with one more parameter, where $go tail-calls the table entry given by its last argument;
     the table has type 0 (as a non-null reference) for its elements, instead of `funcref`, so that
     a call through the table does not need to check the function's type; section lengths fit in one byte as long as `n` is less than 32 */
  var types = [2,96,n].concat(new Array(n).fill(127), [1,127,96,n+1], new Array(n+1).fill(127), [1,127]);
  var body = [0];
  for (var k = 0; k <= n; k++) body.push(32,k);
  body.push(19,0,0,11);
  var bytes = new Uint8Array([0,97,115,109,1,0,0,0,1,types.length].concat(types,
                             [2,7,1,1,101,1,115,0,0,                   /* import "s", the stub */
                              3,2,1,1,
                              4,13,1,64,0,100,0,0,                    /* table of (ref 0) with */
                              128 | (initial_size & 127), 128 | ((initial_size >> 7) & 127), 128 | ((initial_size >> 14) & 127), (initial_size >> 21) & 127,
                              210,0,11,                               /* initialized with the stub */
                              7,9,2,1,103,0,1,1,99,1,0,               /* export "g" and "c" */
                              10,body.length+2,1,body.length], body));
  var exports = new WebAssembly.Instance(new WebAssembly.Module(bytes), { e: { s: wasmTable.get(stub) } }).exports;
  var table = exports.c;
  var go = exports.g;
  var i = reserved_slot || wasmTable.grow(1);
  wasmTable.set(i, go);
  Module.wasm32Table = table;
  Module.wasm32Trampoline = i;
  return i;
});

/* Returns the log position kept with this worker's table, or -1 if
   the worker has no table yet */
EM_JS(int, wasm32_worker_log_seen, (void), {
  if (!Module.wasm32Table) return -1;
  return Module.wasm32LogSeen | 0;
});

EM_JS(void, wasm32_set_worker_log_seen, (int seen), {
  Module.wasm32LogSeen = seen;
});

EM_JS(void, wasm32_reset_slots, (int start, int n, void *stub), {
  var table = Module.wasm32Table;
  var f = wasmTable.get(stub);
  var end = Math.min(start + n, table.length);
  for (var i = start; i < end; i++) table.set(i, f);
});

EM_JS(int, wasm32_grow, (int size, void *stub), {
  var table = Module.wasm32Table;
  if (size > table.length) table.grow(size - table.length, wasmTable.get(stub));
  return table.length;
});

static void catch_up_releases(void);

static void ensure_thread(void) {
  if (!thread_ready) {
    int seen = wasm32_worker_log_seen();
    /* the first thread gets here before any other thread is created */
    if (!reserved_slots) reserved_slots = (U32)wasm32_find_reserved_slots();
    trampoline = (uptr (*)(machine_state *, uptr WASM32_PARAM_REGS(PARAM_REG_TYPE), U32))(uptr)wasm32_thread_init((void *)stub,
                                                                                    ((reserved_slots > 1)
                                                                                     ? TRAMPOLINE_RESERVED_SLOT
                                                                                     : 0),
                                                                                    2 + WASM32_PARAM_REG_COUNT,
                                                                                    wasm32_initial_table_size);
    table_size = (U32)wasm32_grow(0, (void *)stub); /* the size of a reused table */
    thread_ready = 1;
    if (seen < 0) {
      /* a new table holds only `stub` */
      log_seen = __atomic_load_n(&log_end, __ATOMIC_SEQ_CST);
      wasm32_set_worker_log_seen((int)log_seen);
    } else
      log_seen = (U32)seen;
  }
  catch_up_releases();
}

/* Resets slots in this thread's table that have been released since
   the thread last caught up */
static void catch_up_releases(void) {
  U32 end, s;

  if (__atomic_load_n(&log_end, __ATOMIC_SEQ_CST) == log_seen) return;

  s_thread_mutex_lock(&log_mutex);
  end = log_end;
  if ((end - log_seen) > (end - log_start)) {
    /* fell behind the log's start */
    wasm32_reset_slots(0, (int)table_size, (void *)stub);
  } else {
    for (s = log_seen; s != end; s++) {
      U32 k = 2 * (s - log_start);
      wasm32_reset_slots((int)release_log[k], (int)release_log[k+1], (void *)stub);
    }
  }
  log_seen = end;
  s_thread_mutex_unlock(&log_mutex);

  wasm32_set_worker_log_seen((int)end);
}

static void log_release(U32 base, U32 count) {
  s_thread_mutex_lock(&log_mutex);
  if (log_end - log_start >= MAX_LOG_RANGES)
    log_start = log_end;
  if (2 * (log_end - log_start + 1) > log_alloc) {
    log_alloc = (log_alloc ? 2 * log_alloc : 256);
    release_log = realloc(release_log, log_alloc * sizeof(U32));
  }
  release_log[2 * (log_end - log_start)] = base;
  release_log[2 * (log_end - log_start) + 1] = count;
  __atomic_store_n(&log_end, log_end + 1, __ATOMIC_SEQ_CST);
  s_thread_mutex_unlock(&log_mutex);
}

void S_wasm32_reactivated(void) {
  if (thread_ready) catch_up_releases();
}

/* Grows this thread's table to cover all allocated slots */
static void sync_table_size(void) {
  U32 n;
  s_thread_mutex_lock(&registry_mutex);
  n = next_slot;
  s_thread_mutex_unlock(&registry_mutex);
  if (n > table_size)
    table_size = (U32)wasm32_grow((int)n, (void *)stub);
}

static void instantiate_module(wasm32_module *m);

/* Called in place of a function that is not yet instantiated in this thread */
static uptr stub(machine_state *ms, uptr ip WASM32_PARAM_REGS(PARAM_REG_DECL)) {
  U32 slot = *(U32 *)TO_VOIDP(ip) >> WASM32_SUB_BITS;
  wasm32_module m;
  iptr i;
  WASM32_PARAM_REGS(PARAM_REG_SAVE)
  s_thread_mutex_lock(&registry_mutex);
  i = find_module(slot);
  if (i >= 0) m = registry[i];
  s_thread_mutex_unlock(&registry_mutex);
  if (i < 0)
    S_error_abort("wasm32: jump to code that is not registered");
  /* the module's bytes cannot be freed concurrently, since a module
     is released only during a collection, while this thread is not
     active */
  instantiate_module(&m);
  return ip;
}

/* Called by compiled code for a slot beyond this thread's table */
static uptr resync(machine_state *ms, uptr ip WASM32_PARAM_REGS(PARAM_REG_DECL)) {
  WASM32_PARAM_REGS(PARAM_REG_SAVE)
  sync_table_size();
  return ip;
}
# endif

/* Emscripten's stack primitives, used by compiled code to allocate
   space for foreign-call arguments */
extern void *_emscripten_stack_alloc(size_t);
extern void _emscripten_stack_restore(void *);

static void wasm32_deactivate(void) {
# ifdef PTHREADS
  Sdeactivate_thread();
# endif
}

static void wasm32_activate(void) {
# ifdef PTHREADS
  (void)S_activate_thread();
# endif
}

static void wasm32_save_errno(void) {
  ptr tc = get_thread_context();
  U(tc) = S_save_errno();
}

/* For a callable's stub (see "wasm32-gen.ss") */
static int wasm32_callable_activate(void) {
# ifdef PTHREADS
  return S_activate_thread();
# else
  return 0;
# endif
}

static void *wasm32_callable_arena(void) {
  return S_get_call_arena(get_thread_context());
}

static void wasm32_callable_invoke(ptr vec) {
  ptr tc = get_thread_context();
  ptr caller_saved[4]; /* first four registers are preserved */
  memcpy(caller_saved, &PBREGS(tc, 0), sizeof(caller_saved));
  S_generic_invoke(tc, Svector_ref(vec, 0));
  memcpy(&PBREGS(tc, 0), caller_saved, sizeof(caller_saved));
}

static void wasm32_callable_deactivate(int state) {
# ifdef PTHREADS
  S_unactivate_thread(state);
# else
  (void)state;
# endif
}

# ifdef PTHREADS
static void wasm32_callable_sync(void);
# endif

/* Helpers that compiled code calls; keep in sync with "wasm32-gen.ss" */
# define HELPER_RESYNC 2
# define HELPER_CALLABLE_VERSION 14
static void *wasm32_helpers[15] = { (void *)S_pb_interp, (void *)S_ffi_call,
# ifdef PTHREADS
                                   (void *)resync,
# else
                                   NULL,
# endif
                                   (void *)emscripten_stack_get_current,
                                   (void *)_emscripten_stack_alloc,
                                   (void *)_emscripten_stack_restore,
                                   (void *)wasm32_deactivate,
                                   (void *)wasm32_activate,
                                   (void *)wasm32_save_errno,
                                   (void *)wasm32_callable_activate,
                                   (void *)wasm32_callable_arena,
                                   (void *)wasm32_callable_invoke,
                                   (void *)wasm32_callable_deactivate,
# ifdef PTHREADS
                                   (void *)wasm32_callable_sync,
# else
                                   NULL,
# endif
                                   NULL /* with threads, the version of callables */ };

void S_pb_interp(ptr tc, void *bytecode) {
  machine_state * RESTRICT_PTR ms = (machine_state *)&PBREGS(tc, 0);
  uptr ip = TO_PTR(bytecode);

  regs[0] = (uptr)tc;

# ifdef PTHREADS
  ensure_thread();
# endif

  do {
    U32 w = *(U32 *)TO_VOIDP(ip);
    if ((w >> WASM32_SUB_BITS) == 0)
      S_error_abort("wasm32: jump to code that is not installed");
# ifdef PTHREADS
    if ((w >> WASM32_SUB_BITS) >= table_size)
      sync_table_size();
    ip = trampoline(ms, ip WASM32_PARAM_REGS(PARAM_REG_ARG), w >> WASM32_SUB_BITS);
# else
    ip = ((wasm32_func_t)(uptr)(w >> WASM32_SUB_BITS))(ms, ip WASM32_PARAM_REGS(PARAM_REG_ARG));
# endif
  } while (ip != 0);
}

/* The trailer of a code object's content, if it has Wasm functions;
   it is preceded by a wasm32_piece for each piece, and those are
   preceded by `n_entries` entry offsets, grouped by piece */
typedef struct {
  U32 types_offset, n_pieces, n_entries, magic, installed;
} wasm32_trailer;

/* Extra function types of a code object, at `types_offset` within its
   content when that offset is not 0: the number of types, the number
   of sites, the number of direct calls, a content offset and type
   index for each site, where a function body refers to the type with a
   5-byte LEB128 to be patched, a content offset for a function index to
   be patched and the content offset of the target's address for each
   direct call, and the byte length of the encoded types, followed by the types
   padded to 4 bytes, and then a callable's stub: the stub body's
   length (0 if there is no stub), the length of its encoded type,
   the type padded to 4 bytes, and the body */
typedef struct {
  U32 n_types, n_sites, n_calls;
} wasm32_extra_types;

# define EXTRA_TYPES(co, t) ((wasm32_extra_types *)TO_VOIDP((uptr)&CODEIT(co, 0) + (t)->types_offset))
# define EXTRA_SITES(x) ((U32 *)((x) + 1))
# define EXTRA_CALLS(x) (EXTRA_SITES(x) + 2 * (x)->n_sites)
# define EXTRA_TYPES_LEN(x) (EXTRA_CALLS(x)[2 * (x)->n_calls])
# define EXTRA_TYPES_BYTES(x) ((octet *)&EXTRA_CALLS(x)[2 * (x)->n_calls + 1])
# define PAD4(n) (((n) + 3) & ~(uptr)3)
# define EXTRA_STUB(x) ((U32 *)(EXTRA_TYPES_BYTES(x) + PAD4(EXTRA_TYPES_LEN(x))))
# define STUB_BODY_LEN(st) ((st)[0])
# define STUB_TYPE_LEN(st) ((st)[1])
# define STUB_TYPE(st) ((octet *)&(st)[2])
# define STUB_BODY(st) (STUB_TYPE(st) + PAD4(STUB_TYPE_LEN(st)))

typedef struct {
  U32 body_offset, body_len, n_entries;
} wasm32_piece;

# define TRAILER_PIECES(t) ((wasm32_piece *)(t) - (t)->n_pieces)
# define TRAILER_ENTRIES(t) ((U32 *)TRAILER_PIECES(t) - (t)->n_entries)

static wasm32_trailer *code_trailer(ptr co) {
  iptr len = CODELEN(co);
  wasm32_trailer *t;
  if (len < (iptr)sizeof(wasm32_trailer)) return NULL;
  t = (wasm32_trailer *)TO_VOIDP((uptr)&CODEIT(co, 0) + len - sizeof(wasm32_trailer));
  if (t->magic != WASM32_MAGIC) {
    if ((t->magic == WASM32_OLD_MAGIC) || (t->magic == WASM32_OLD_MAGIC2))
      S_error_abort("wasm32: code was compiled for an older version; recompile it");
    return NULL;
  }
  return t;
}

# ifdef PTHREADS
/* Instantiates a module in this thread, putting its functions in the
   thread's table for compiled code starting at slot `base` */
EM_JS(int, wasm32_instantiate_at, (const void *bytes, int len, int base, void *helpers), {
  try {
    /* copy, since the memory is shared */
    var m = new WebAssembly.Module(HEAPU8.slice(bytes, bytes + len));
    new WebAssembly.Instance(m, { e: { m: wasmMemory, t: wasmTable, c: Module.wasm32Table, h: helpers, b: base } });
    return 1;
  } catch (e) {
    err("wasm32: " + e);
    return 0;
  }
});

static void instantiate_module(wasm32_module *m) {
  /* the table may not cover the whole module even if it covers the
     called slot, since a module can be allocated from released slots
     that straddle the end of this thread's table */
  if (m->base + m->count > table_size)
    sync_table_size();
  if (!wasm32_instantiate_at(m->bytes, (int)m->len, (int)m->base, wasm32_helpers))
    S_error_abort("wasm32: failed to instantiate compiled code");
}
# else
EM_JS(int, wasm32_table_grow, (int count), {
  return wasmTable.grow(count);
});

EM_JS(void, wasm32_clear_slots, (int start, int n), {
  for (var i = 0; i < n; i++) wasmTable.set(start + i, null);
});

/* Instantiates a module, putting its functions in the table starting
   at `base`; returns 0 on failure */
EM_JS(int, wasm32_instantiate, (const void *bytes, int len, int base, void *helpers), {
  try {
    var m = new WebAssembly.Module(HEAPU8.subarray(bytes, bytes + len));
    new WebAssembly.Instance(m, { e: { m: wasmMemory, t: wasmTable, h: helpers, b: base } });
    return 1;
  } catch (e) {
    err("wasm32: " + e);
    return 0;
  }
});

# endif

/* With threads, a pending code object is paired with the thread
   context that created it, and only that thread installs it, since
   other threads' code objects may be incomplete */
void S_wasm32_note_code(ptr co) {
# ifdef PTHREADS
  ptr p = Scons(Scons(get_thread_context(), co), Snil);
  s_thread_mutex_lock(&registry_mutex);
  INITCDR(p) = S_G.wasm32_pending;
  S_G.wasm32_pending = p;
  s_thread_mutex_unlock(&registry_mutex);
# else
  S_G.wasm32_pending = Scons(co, S_G.wasm32_pending);
# endif
}

static octet *put_uleb(octet *p, uptr n) {
  do {
    octet b = n & 0x7F;
    n >>= 7;
    *(p++) = b | (n ? 0x80 : 0);
  } while (n);
  return p;
}

# define ULEB_MAX 5
# define MAX_MODULE_BYTES (4 * 1024 * 1024)

/* Statistics, reported at exit when the `WASM32_STATS` environment
   variable is set */
static iptr stats_modules, stats_codes, stats_entries;
static uptr stats_bytes;
static double stats_ms;
static iptr stats_direct, stats_forwarded;

static void report_stats(void) {
  fprintf(stderr, "wasm32: %ld modules (%ld released), %ld code objects, %ld entries, %lu body bytes, %ld direct calls (%ld forwarded), %.0f ms to install\n",
          (long)stats_modules, (long)stats_released, (long)stats_codes, (long)stats_entries, (unsigned long)stats_bytes,
          (long)stats_direct, (long)stats_forwarded, stats_ms);
}

static void init_stats(void) {
  static int initialized = 0;
  if (!initialized) {
    initialized = 1;
    if (getenv("WASM32_STATS")) atexit(report_stats);
  }
}

# define MAX_NAME_CHARS 64

/* Writes a function name for the name section: the code object's name
   plus "#<piece>" for a piece after the first */
static octet *put_name(octet *p, ptr co, iptr piece) {
  ptr name = CODENAME(co);
  octet buf[4 * MAX_NAME_CHARS + 16], *q = buf;
  if (Sstringp(name)) {
    iptr i, len = Sstring_length(name);
    if (len > MAX_NAME_CHARS) len = MAX_NAME_CHARS;
    for (i = 0; i < len; i++) {
      U32 c = Sstring_ref(name, i);
      if (c < 0x80) *(q++) = c;
      else if (c < 0x800) { *(q++) = 0xC0 | (c >> 6); *(q++) = 0x80 | (c & 0x3F); }
      else if (c < 0x10000) { *(q++) = 0xE0 | (c >> 12); *(q++) = 0x80 | ((c >> 6) & 0x3F); *(q++) = 0x80 | (c & 0x3F); }
      else { *(q++) = 0xF0 | (c >> 18); *(q++) = 0x80 | ((c >> 12) & 0x3F);
             *(q++) = 0x80 | ((c >> 6) & 0x3F); *(q++) = 0x80 | (c & 0x3F); }
    }
  } else {
    memcpy(q, "?", 1); q += 1;
  }
  if (piece > 0) q += sprintf((char *)q, "#%ld", (long)piece);
  p = put_uleb(p, q - buf);
  memcpy(p, buf, q - buf);
  return p + (q - buf);
}

/* Every module starts with the same types and imports */
static const octet module_types[] = WASM32_TYPE_SECTION;
# ifdef PTHREADS
static const octet module_imports[] = {
  5,
  1, 'e', 1, 'm', 2, 3, 0, 0x80, 0x80, 4, /* shared memory, min 0, max 4GB */
  1, 'e', 1, 't', 1, 0x70, 0, 0,    /* table 0, Emscripten's: funcref table, min 0 */
  1, 'e', 1, 'c', 1, 0x64, 0, 0, 0, /* table 1, for compiled code: (ref 0) table, min 0 */
  1, 'e', 1, 'h', 3, 0x7F, 0,       /* helpers: immutable i32 global */
  1, 'e', 1, 'b', 3, 0x7F, 0        /* table base: immutable i32 global */
};
# else
static const octet module_imports[] = {
  4,
  1, 'e', 1, 'm', 2, 0, 0,          /* memory, min 0 */
  1, 'e', 1, 't', 1, 0x70, 0, 0,    /* funcref table, min 0 */
  1, 'e', 1, 'h', 3, 0x7F, 0,       /* helpers: immutable i32 global */
  1, 'e', 1, 'b', 3, 0x7F, 0        /* table base: immutable i32 global */
};
# endif

/* Writes `n` as a 5-byte LEB128, which is how a compiled function body
   has an index that needs to be patched */
static void patch_uleb(octet *q, U32 n) {
  q[0] = 0x80 | (n & 0x7F);
  q[1] = 0x80 | ((n >> 7) & 0x7F);
  q[2] = 0x80 | ((n >> 14) & 0x7F);
  q[3] = 0x80 | ((n >> 21) & 0x7F);
  q[4] = (n >> 28) & 0x7F;
}

/* For resolving direct calls: code objects sorted by address */
typedef struct { uptr start, end; ptr co; U32 fn; } code_range;

static int compare_code_ranges(const void *a, const void *b) {
  uptr x = ((const code_range *)a)->start, y = ((const code_range *)b)->start;
  return (x < y) ? -1 : (x > y);
}

/* Returns the index in the module of the function that has an entry at
   address `ip`, or -1 if it's not in the module */
static iptr find_function(code_range *ranges, iptr count, uptr ip) {
  iptr lo = 0, hi = count, j;
  U32 k, e;
  while (lo < hi) {
    iptr mid = (lo + hi) / 2;
    if (ranges[mid].end <= ip) lo = mid + 1; else hi = mid;
  }
  if ((lo < count) && (ranges[lo].start <= ip)) {
    wasm32_trailer *t = code_trailer(ranges[lo].co);
    wasm32_piece *pieces = TRAILER_PIECES(t);
    U32 *entries = TRAILER_ENTRIES(t);
    for (j = 0, e = 0; j < (iptr)t->n_pieces; j++)
      for (k = 0; k < pieces[j].n_entries; k++, e++)
        if (entries[e] == ip - ranges[lo].start)
          return ranges[lo].fn + j;
  }
  return -1;
}

/* Writes a function that forwards its arguments to the function that
   is found through the dispatch word at its address argument; it is
   the target of a direct call to code that is in a different module,
   which can happen when a batch is too large for one module */
# define FORWARD_MAX_BYTES (64 + 4 * (2 + WASM32_PARAM_REG_COUNT))
static octet *put_forward(octet *p) {
  octet *len = p++;
  int i, n = 2 + WASM32_PARAM_REG_COUNT; /* also the index of the local variable */
  *(p++) = 1; *(p++) = 1; *(p++) = 0x7F;                               /* one i32 local */
  *(p++) = 0x20; *(p++) = 1; *(p++) = 0x28; *(p++) = 2; *(p++) = 0;    /* load dispatch word */
  *(p++) = 0x41; *(p++) = WASM32_SUB_BITS; *(p++) = 0x76;              /* shift to get slot */
  *(p++) = 0x21; *(p++) = n;
# ifdef PTHREADS
  /* as in compiled code, call `resync` if this thread's table is too small */
  *(p++) = 0x20; *(p++) = n; *(p++) = 0xFC; *(p++) = 16; *(p++) = 1; *(p++) = 0x4F; /* slot >= table.size */
  *(p++) = 0x04; *(p++) = 0x40;
  for (i = 0; i < n; i++) { *(p++) = 0x20; *(p++) = i; }
  *(p++) = 0x23; *(p++) = 0; *(p++) = 0x28; *(p++) = 2; *(p++) = HELPER_RESYNC * sizeof(void *);
  *(p++) = 0x13; *(p++) = 0; *(p++) = 0;
  *(p++) = 0x0B;
# endif
  for (i = 0; i < n; i++) { *(p++) = 0x20; *(p++) = i; }
  *(p++) = 0x20; *(p++) = n;
# ifdef PTHREADS
  *(p++) = 0x13; *(p++) = 0; *(p++) = 1;
# else
  *(p++) = 0x13; *(p++) = 0; *(p++) = 0;
# endif
  *(p++) = 0x0B;
  *len = (octet)(p - len - 1); /* fits in 7 bits */
  return p;
}

static void install_batch(ptr *codes, iptr count, uptr body_bytes) {
  iptr i, j, k, e, total = 0, fn, n_extra_types = 0, type_base;
  uptr extra_type_bytes = 0;
  uptr max_len;
  octet *bytes, *p, *sec, *sub;
  int base;
  U32 live;
  code_range *ranges = NULL;
  iptr n_calls = 0, call, forward = 0, *call_fns = NULL;

  double start_ms = emscripten_get_now();

  init_stats();

  for (i = 0; i < count; i++) {
    wasm32_trailer *t = code_trailer(codes[i]);
    total += t->n_pieces;
    stats_entries += t->n_entries;
    if (t->types_offset) {
      wasm32_extra_types *x = EXTRA_TYPES(codes[i], t);
      n_extra_types += x->n_types;
      extra_type_bytes += EXTRA_TYPES_LEN(x);
      n_calls += x->n_calls;
    }
  }

  if (n_calls > 0) {
    /* find the target of each direct call */
    ranges = malloc(count * sizeof(code_range));
    call_fns = malloc(n_calls * sizeof(iptr));
    for (i = 0, fn = 0; i < count; i++) {
      ranges[i].co = codes[i];
      ranges[i].start = (uptr)&CODEIT(codes[i], 0);
      ranges[i].end = ranges[i].start + CODELEN(codes[i]);
      ranges[i].fn = (U32)fn;
      fn += code_trailer(codes[i])->n_pieces;
    }
    qsort(ranges, count, sizeof(code_range), compare_code_ranges);
    for (i = 0, call = 0; i < count; i++) {
      wasm32_trailer *t = code_trailer(codes[i]);
      if (t->types_offset) {
        wasm32_extra_types *x = EXTRA_TYPES(codes[i], t);
        for (k = 0; k < (iptr)x->n_calls; k++, call++) {
          uptr ip = *(U32 *)TO_VOIDP((uptr)&CODEIT(codes[i], 0) + EXTRA_CALLS(x)[2 * k + 1]);
          call_fns[call] = find_function(ranges, count, ip);
          if (call_fns[call] < 0) {
            call_fns[call] = total;
            forward = 1;
            stats_forwarded++;
          }
        }
      }
    }
    stats_direct += n_calls;
    free(ranges);
  }

  stats_modules++;
  stats_codes += count;
  stats_bytes += body_bytes;

  {
    int pinned = 0;
    live = 0;
    for (i = 0; i < count; i++) {
      if (GENERATION(codes[i]) == static_generation)
        pinned = 1;
      else
        live++;
    }
    live += pinned;
  }

  max_len = 8 + (1 + 2 * ULEB_MAX + sizeof(module_types) + extra_type_bytes) + (1 + ULEB_MAX + sizeof(module_imports))
    + (1 + 2 * ULEB_MAX + total) + (1 + 3 * ULEB_MAX + 6 + total * (ULEB_MAX + 2))
    + (1 + 2 * ULEB_MAX + total * ULEB_MAX + body_bytes)
    + (1 + 3 * ULEB_MAX + 5 + total * (3 * ULEB_MAX + 4 * MAX_NAME_CHARS + 16))
    + 1 + FORWARD_MAX_BYTES;
  p = bytes = malloc(max_len);

# define START_SECTION(id) (*(p++) = (id), sec = p, p += ULEB_MAX)
# define END_SECTION() do { uptr n = p - (sec + ULEB_MAX); octet *q = put_uleb(sec, n); \
                            memmove(q, sec + ULEB_MAX, n); p = q + n; } while (0)

  memcpy(p, "\0asm\1\0\0\0", 8); p += 8;

  /* the fixed types (whose count fits in one byte), then each code
     object's extra types */
  START_SECTION(1);
  p = put_uleb(p, module_types[0] + n_extra_types);
  memcpy(p, module_types + 1, sizeof(module_types) - 1); p += sizeof(module_types) - 1;
  for (i = 0; i < count; i++) {
    wasm32_trailer *t = code_trailer(codes[i]);
    if (t->types_offset) {
      wasm32_extra_types *x = EXTRA_TYPES(codes[i], t);
      memcpy(p, EXTRA_TYPES_BYTES(x), EXTRA_TYPES_LEN(x));
      p += EXTRA_TYPES_LEN(x);
    }
  }
  END_SECTION();

  START_SECTION(2);
  memcpy(p, module_imports, sizeof(module_imports)); p += sizeof(module_imports);
  END_SECTION();

  START_SECTION(3);
  p = put_uleb(p, total + forward);
  for (i = 0; i < total + forward; i++) *(p++) = 0;
  END_SECTION();

  START_SECTION(9); /* elements: functions into the table at `b` */
  *(p++) = 1;
# ifdef PTHREADS
  *(p++) = 6; *(p++) = 1; /* table 1, with expressions as elements */
  *(p++) = 0x23; *(p++) = 1; *(p++) = 0x0B;
  *(p++) = 0x64; *(p++) = 0; /* (ref 0) */
# else
  *(p++) = 0; *(p++) = 0x23; *(p++) = 1; *(p++) = 0x0B;
# endif
  p = put_uleb(p, total);
  for (i = 0; i < total; i++) {
# ifdef PTHREADS
    *(p++) = 0xD2; p = put_uleb(p, i); *(p++) = 0x0B; /* ref.func */
# else
    p = put_uleb(p, i);
# endif
  }
  END_SECTION();

  START_SECTION(10);
  p = put_uleb(p, total + forward);
  type_base = module_types[0];
  call = 0;
  for (i = 0; i < count; i++) {
    ptr co = codes[i];
    wasm32_trailer *t = code_trailer(co);
    wasm32_piece *pieces = TRAILER_PIECES(t);
    wasm32_extra_types *x = (t->types_offset ? EXTRA_TYPES(co, t) : NULL);
    for (j = 0; j < (iptr)t->n_pieces; j++) {
      U32 start = pieces[j].body_offset, len = pieces[j].body_len;
      p = put_uleb(p, len);
      memcpy(p, TO_VOIDP((uptr)&CODEIT(co, 0) + start), len);
      if (x) {
        /* patch references to extra types */
        U32 *sites = EXTRA_SITES(x);
        for (k = 0; k < (iptr)x->n_sites; k++) {
          U32 off = sites[2 * k];
          if ((off >= start) && (off < start + len)) {
            patch_uleb(p + (off - start), (U32)type_base + sites[2 * k + 1]);
          }
        }
        /* patch targets of direct calls */
        sites = EXTRA_CALLS(x);
        for (k = 0; k < (iptr)x->n_calls; k++) {
          U32 off = sites[2 * k];
          if ((off >= start) && (off < start + len))
            patch_uleb(p + (off - start), (U32)call_fns[call + k]);
        }
      }
      p += len;
    }
    if (x) { type_base += x->n_types; call += x->n_calls; }
  }
  if (forward) p = put_forward(p);
  free(call_fns);
  END_SECTION();

  START_SECTION(0); /* custom "name" section with function names */
  memcpy(p, "\4name", 5); p += 5;
  *(p++) = 1; /* function names */
  sub = p; p += ULEB_MAX;
  p = put_uleb(p, total);
  for (i = 0, fn = 0; i < count; i++) {
    wasm32_trailer *t = code_trailer(codes[i]);
    for (j = 0; j < (iptr)t->n_pieces; j++, fn++) {
      p = put_uleb(p, fn);
      p = put_name(p, codes[i], j);
    }
  }
  { uptr n = p - (sub + ULEB_MAX); octet *q = put_uleb(sub, n);
    memmove(q, sub + ULEB_MAX, n); p = q + n; }
  END_SECTION();

  {
    /* for debugging: write each module to "<prefix><n>.wasm" */
    static const char *dump_prefix = NULL;
    static int dump_checked = 0, dump_count = 0;
    if (!dump_checked) { dump_checked = 1; dump_prefix = getenv("WASM32_DUMP"); }
    if (dump_prefix) {
      char name[1024];
      FILE *df;
      snprintf(name, sizeof(name), "%s%d.wasm", dump_prefix, dump_count++);
      if ((df = fopen(name, "wb"))) { fwrite(bytes, 1, p - bytes, df); fclose(df); }
    }
  }

# ifdef PTHREADS
  {
    wasm32_module m;
    ensure_thread();
    m.bytes = bytes; /* kept for other threads */
    m.len = (U32)(p - bytes);
    m.count = (U32)total;
    m.live = live;
    s_thread_mutex_lock(&registry_mutex);
    if (!take_free_slots((U32)total, &m.base)) {
      if (next_slot + total >= WASM32_MAX_SLOT) {
        s_thread_mutex_unlock(&registry_mutex);
        S_error_abort("wasm32: out of function-table slots");
      }
      m.base = next_slot;
      next_slot += (U32)total;
    }
    add_module(&m);
    s_thread_mutex_unlock(&registry_mutex);
    sync_table_size();
    instantiate_module(&m);
    base = (int)m.base;
  }
# else
  {
    wasm32_module m;
    U32 b;
    if (!take_free_slots((U32)total, &b))
      b = (U32)wasm32_table_grow((int)total);
    if (b + total >= WASM32_MAX_SLOT)
      S_error_abort("wasm32: out of function-table slots");
    if (!wasm32_instantiate(bytes, (int)(p - bytes), (int)b, wasm32_helpers))
      S_error_abort("wasm32: failed to instantiate compiled code");
    free(bytes);
    m.bytes = NULL;
    m.len = 0;
    m.base = b;
    m.count = (U32)total;
    m.live = live;
    add_module(&m);
    base = (int)b;
  }
# endif

  /* write a dispatch word at each entry point */
  for (i = 0, fn = base; i < count; i++) {
    ptr co = codes[i];
    wasm32_trailer *t = code_trailer(co);
    wasm32_piece *pieces = TRAILER_PIECES(t);
    U32 *entries = TRAILER_ENTRIES(t);
    uptr data = (uptr)&CODEIT(co, 0);
    t->installed = (U32)fn;
    for (j = 0, e = 0; j < (iptr)t->n_pieces; j++, fn++) {
      for (k = 0; k < (iptr)pieces[j].n_entries; k++, e++)
        *(U32 *)TO_VOIDP(data + entries[e]) = ((U32)fn << WASM32_SUB_BITS) | (U32)k;
    }
  }

# ifdef PTHREADS
  s_thread_mutex_lock(&registry_mutex);
# endif
  for (i = 0; i < count; i++) {
    IGEN g = GENERATION(codes[i]);
    if (g != static_generation)
      track_code(&tracked[g], codes[i], code_trailer(codes[i])->installed);
  }
# ifdef PTHREADS
  s_thread_mutex_unlock(&registry_mutex);
# endif

  stats_ms += emscripten_get_now() - start_ms;
}

static void release_code(U32 slot) {
  iptr i = find_module(slot);
  wasm32_module m;

  if (i < 0)
    S_error_abort("wasm32: collected code is not registered");
  if (--registry[i].live > 0) return;

  m = registry[i];
  memmove(registry + i, registry + i + 1, (registry_count - i - 1) * sizeof(wasm32_module));
  registry_count--;
# ifdef PTHREADS
  free(m.bytes);
  log_release(m.base, m.count);
# else
  wasm32_clear_slots((int)m.base, (int)m.count);
# endif
  add_free_slots(m.base, m.count);
  stats_released++;
}

/* Called by the collector after it has determined which objects
   survive: `survivor` returns a tracked code object's new address and
   generation, or #f if the code object was not retained */
void S_wasm32_collect_codes(IGEN max_cg, ptr (*survivor)(ptr co, IGEN *g)) {
  IGEN g;

# ifdef PTHREADS
  s_thread_mutex_lock(&registry_mutex);
# endif
  for (g = 0; g <= max_cg; g++) {
    tracked_list l = tracked[g];
    iptr i;
    tracked[g].a = NULL;
    tracked[g].n = tracked[g].alloc = 0;
    for (i = 0; i < l.n; i++) {
      IGEN new_g;
      ptr co = survivor(l.a[i].co, &new_g);
      if (co == Sfalse)
        release_code(l.a[i].slot);
      else if (new_g != static_generation)
        track_code(&tracked[new_g], co, l.a[i].slot);
    }
    free(l.a);
  }
# ifdef PTHREADS
  s_thread_mutex_unlock(&registry_mutex);
  /* reset released slots in this thread's table */
  if (thread_ready) catch_up_releases();
# endif
}

static uptr code_body_bytes(wasm32_trailer *t) {
  wasm32_piece *pieces = TRAILER_PIECES(t);
  uptr n = 0;
  U32 j;
  for (j = 0; j < t->n_pieces; j++) n += pieces[j].body_len;
  return n;
}

/* Installs functions for code objects that need them; doesn't allocate */
void S_wasm32_install_codes(ptr *codes, iptr n) {
  iptr i, start = 0, count = 0;
  uptr body_bytes = 0;

  for (i = 0; i < n; i++) {
    ptr co = codes[i];
    wasm32_trailer *t = code_trailer(co);
    if (t && !t->installed && (t->n_entries > 0)) {
      uptr len = code_body_bytes(t);
      if ((count > 0) && (body_bytes + len > MAX_MODULE_BYTES)) {
        install_batch(codes + start, count, body_bytes);
        count = 0; body_bytes = 0;
      }
      if (count == 0) start = i;
      codes[start + count] = co; /* compact */
      count++;
      body_bytes += len;
    }
  }

  if (count > 0)
    install_batch(codes + start, count, body_bytes);
}

/* Drops a thread's pending code objects. That's needed when an error
   interrupts reading code, because the pending list would otherwise
   keep partially initialized code objects reachable for a collection
   and for the next install. It's also needed when a thread is being
   destroyed, because a later thread could get the same thread context. */
void S_wasm32_drop_pending(UNUSED ptr tc) {
# ifdef PTHREADS
  ptr prev = Snil, l;
  s_thread_mutex_lock(&registry_mutex);
  for (l = S_G.wasm32_pending; l != Snil; l = Scdr(l)) {
    if (Scar(Scar(l)) == tc) {
      if (prev == Snil)
        S_G.wasm32_pending = Scdr(l);
      else
        S_dirty_set(&INITCDR(prev), Scdr(l));
    } else
      prev = l;
  }
  s_thread_mutex_unlock(&registry_mutex);
# else
  S_G.wasm32_pending = Snil;
# endif
}

/* Installs functions for all code objects created since the last call */
void S_wasm32_install_pending(UNUSED ptr tc) {
  ptr l;
  iptr n = 0, i;
  ptr *codes;

# ifdef PTHREADS
  /* take this thread's code objects, and keep the others in new pairs
     (to avoid mutating pairs that might be in an old generation); the
     mutex is held throughout, so that other threads always find their
     own code objects in the list, and allocating here cannot trigger a
     collection */
  {
    ptr all, others = Snil, last = Snil;
    s_thread_mutex_lock(&registry_mutex);
    all = S_G.wasm32_pending;
    l = Snil;
    for (; all != Snil; all = Scdr(all)) {
      ptr p = Scar(all);
      if (Scar(p) == tc)
        l = Scons(Scdr(p), l); /* reverses to oldest first */
      else {
        ptr c = Scons(p, Snil);
        if (last == Snil) others = c; else INITCDR(last) = c;
        last = c;
      }
    }
    S_G.wasm32_pending = others;
    s_thread_mutex_unlock(&registry_mutex);
  }
  if (l == Snil) return;
  for (ptr ls = l; ls != Snil; ls = Scdr(ls)) n++;
  codes = malloc(n * sizeof(ptr));
  for (i = 0; l != Snil; l = Scdr(l)) codes[i++] = Scar(l);
  S_wasm32_install_codes(codes, n);
  free(codes);
  return;
# else
  l = S_G.wasm32_pending;
  if (l == Snil) return;
  S_G.wasm32_pending = Snil;
# endif

  for (ptr ls = l; ls != Snil; ls = Scdr(ls)) n++;
  codes = malloc(n * sizeof(ptr));
  /* the list is newest first; use creation order */
  for (i = n; l != Snil; l = Scdr(l)) codes[--i] = Scar(l);
  S_wasm32_install_codes(codes, n);
  free(codes);
}

/* Foreign callables: a callable's code object has a stub with the
   callable's C type (see "wasm32-gen.ss"), and each callable gets its
   own instance of the stub, which imports the callable's immobile
   vector as global 1. The vector holds the code object, the type
   description, and the entry point: the stub's index in Emscripten's
   function table.

   With threads, each thread has its own copy of Emscripten's table,
   so a callable's index is allocated globally (not below the creating
   thread's table size), and a registry keeps each callable's module,
   so that other threads can add the callable to their tables. Each
   change to the registry increments a version number that is stored
   as a helper, and compiled code calls `wasm32_callable_sync` before
   a foreign call if the version differs from the one recorded in the
   thread context, so a thread catches up before C code might call a
   callable. */

# ifdef PTHREADS
typedef struct {
  U32 index, version, len;
  octet *bytes; /* NULL for a callable that is gone */
  void *vec;
} wasm32_callable;

static wasm32_callable *callables; /* protected by registry_mutex */
static iptr n_callables, callables_alloc;
static U32 callables_next_index, callables_version;
static __thread U32 callables_seen;

static void publish_callables_version(void) {
  __atomic_store_n((uptr *)&wasm32_helpers[HELPER_CALLABLE_VERSION], (uptr)callables_version, __ATOMIC_SEQ_CST);
}

EM_JS(int, wasm32_table_length, (void), {
  return wasmTable.length;
});

/* Adds a callable to this thread's table at `index`, returning 0 on failure */
EM_JS(int, wasm32_set_callable, (const void *bytes, int len, void *vec, void *helpers, int index), {
  try {
    var mine = Module.wasm32Callables || (Module.wasm32Callables = new Set());
    if (index < wasmTable.length) {
      if (wasmTable.get(index) && !mine.has(index)) {
        err("wasm32: table slot " + index + " for a callable is in use");
        return 0;
      }
    } else
      wasmTable.grow(index + 1 - wasmTable.length, null);
    var m = new WebAssembly.Module(HEAPU8.slice(bytes, bytes + len));
    var imports = { m: wasmMemory, t: wasmTable, c: Module.wasm32Table, h: helpers, b: vec };
    wasmTable.set(index, new WebAssembly.Instance(m, { e: imports }).exports.f);
    mine.add(index);
    return 1;
  } catch (e) {
    err("wasm32: " + e);
    return 0;
  }
});

EM_JS(void, wasm32_clear_callable, (int index), {
  var mine = Module.wasm32Callables;
  if (mine && mine.has(index)) {
    wasmTable.set(index, null);
    mine.delete(index);
  }
});

/* Takes ownership of `bytes` and returns the callable's index */
static U32 register_callable(octet *bytes, U32 len, void *vec) {
  wasm32_callable *c = NULL;
  iptr i;

  s_thread_mutex_lock(&registry_mutex);
  for (i = 0; i < n_callables; i++) {
    if (!callables[i].bytes) {
      c = &callables[i];
      break;
    }
  }
  if (!c) {
    U32 index = callables_next_index;
    if (n_callables == callables_alloc) {
      callables_alloc = (callables_alloc ? 2 * callables_alloc : 16);
      callables = realloc(callables, callables_alloc * sizeof(wasm32_callable));
    }
    c = &callables[n_callables++];
    if (reserved_slots > 1) {
      if (index <= TRAMPOLINE_RESERVED_SLOT) index = TRAMPOLINE_RESERVED_SLOT + 1;
      if (index >= reserved_slots)
        S_error_abort("wasm32: too many foreign callables for reserved table slots");
    } else {
      U32 size = (U32)wasm32_table_length();
      if (index < size) index = size;
    }
    callables_next_index = index + 1;
    c->index = index;
  }
  c->bytes = bytes;
  c->len = len;
  c->vec = vec;
  c->version = ++callables_version;
  publish_callables_version();
  s_thread_mutex_unlock(&registry_mutex);

  return c->index;
}

static void unregister_callable(U32 index) {
  iptr i;

  s_thread_mutex_lock(&registry_mutex);
  for (i = 0; i < n_callables; i++) {
    wasm32_callable *c = &callables[i];
    if (c->bytes && (c->index == index)) {
      free(c->bytes);
      c->bytes = NULL;
      c->vec = NULL;
      c->version = ++callables_version;
      publish_callables_version();
      break;
    }
  }
  s_thread_mutex_unlock(&registry_mutex);
}

void S_wasm32_sync_callables(void) {
  wasm32_callable_sync(); /* also catches up with released slots */
}

/* C code might create a thread that calls a callable without calling
   `Sactivate_thread` first, so a thread created by `pthread_create`
   (which is wrapped at link time) starts by adding callables to its
   table */
typedef struct {
  void *(*proc)(void *);
  void *arg;
} wasm32_thread_start;

extern int __real_pthread_create(pthread_t *t, const pthread_attr_t *attr, void *(*proc)(void *), void *arg);

static void *start_thread(void *_ts) {
  wasm32_thread_start ts = *(wasm32_thread_start *)_ts;
  free(_ts);
  if (__atomic_load_n((uptr *)&wasm32_helpers[HELPER_CALLABLE_VERSION], __ATOMIC_SEQ_CST) != 0)
    wasm32_callable_sync();
  return ts.proc(ts.arg);
}

int __wrap_pthread_create(pthread_t *t, const pthread_attr_t *attr, void *(*proc)(void *), void *arg) {
  wasm32_thread_start *ts = malloc(sizeof(wasm32_thread_start));
  int r;
  ts->proc = proc;
  ts->arg = arg;
  r = __real_pthread_create(t, attr, start_thread, ts);
  if (r != 0) free(ts);
  return r;
}

/* Brings this thread's table up to date with the registry */
static void wasm32_callable_sync(void) {
  ptr tc = get_thread_context();
  iptr i;
  U32 v;

  ensure_thread();

  s_thread_mutex_lock(&registry_mutex);
  v = callables_version;
  if (v != callables_seen) {
    for (i = 0; i < n_callables; i++) {
      wasm32_callable *c = &callables[i];
      if (c->version > callables_seen) {
        if (c->bytes) {
          if (!wasm32_set_callable(c->bytes, (int)c->len, c->vec, wasm32_helpers, (int)c->index))
            S_error_abort("wasm32: failed to instantiate callable");
        } else
          wasm32_clear_callable((int)c->index);
      }
    }
    callables_seen = v;
  }
  s_thread_mutex_unlock(&registry_mutex);

  if (tc) /* NULL in a thread that is not (yet) activated */
    WASM32SEEN(tc, 0) = v;
}
# else
/* Instantiates a callable's module, returning the index of its
   function in Emscripten's table, or -1 on failure */
EM_JS(int, wasm32_make_callable, (const void *bytes, int len, void *vec, void *helpers), {
  try {
    var m = new WebAssembly.Module(HEAPU8.subarray(bytes, bytes + len));
    var f = new WebAssembly.Instance(m, { e: { m: wasmMemory, t: wasmTable, h: helpers, b: vec } }).exports.f;
    var free = Module.wasm32FreeCallables;
    var i = (free && free.length) ? free.pop() : wasmTable.grow(1);
    wasmTable.set(i, f);
    return i;
  } catch (e) {
    err("wasm32: " + e);
    return -1;
  }
});

EM_JS(void, wasm32_free_callable, (int i), {
  wasmTable.set(i, null);
  (Module.wasm32FreeCallables = Module.wasm32FreeCallables || []).push(i);
});
# endif

static ptr prune_callables(void);

ptr S_ffi_closure(ptr types, ptr co) {
  wasm32_trailer *t = code_trailer(co);
  wasm32_extra_types *x;
  U32 *st;
  octet *bytes, *p, *sec;
  ptr vec, entry, dead;
  int idx;

  if (!t || !t->types_offset)
    S_error_abort("wasm32: callable code has no stub");
  x = EXTRA_TYPES(co, t);
  st = EXTRA_STUB(x);
  if (STUB_BODY_LEN(st) == 0)
    S_error_abort("wasm32: callable code has no stub");

  vec = S_vector_in(get_thread_context(), space_immobile_impure, 0, 3);
  S_immobilize_object(vec);
  Svector_set(vec, 0, co);
  Svector_set(vec, 1, types);
  Svector_set(vec, 2, FIX(0));

  p = bytes = malloc(8 + (1 + ULEB_MAX + sizeof(module_types) + STUB_TYPE_LEN(st))
                     + (1 + ULEB_MAX + sizeof(module_imports))
                     + (1 + ULEB_MAX + 1 + ULEB_MAX)
                     + (1 + ULEB_MAX + 5)
                     + (1 + ULEB_MAX + 1 + ULEB_MAX + STUB_BODY_LEN(st)));

  memcpy(p, "\0asm\1\0\0\0", 8); p += 8;

  START_SECTION(1);
  p = put_uleb(p, module_types[0] + 1);
  memcpy(p, module_types + 1, sizeof(module_types) - 1); p += sizeof(module_types) - 1;
  memcpy(p, STUB_TYPE(st), STUB_TYPE_LEN(st)); p += STUB_TYPE_LEN(st);
  END_SECTION();

  START_SECTION(2);
  memcpy(p, module_imports, sizeof(module_imports)); p += sizeof(module_imports);
  END_SECTION();

  START_SECTION(3);
  *(p++) = 1;
  p = put_uleb(p, module_types[0]);
  END_SECTION();

  START_SECTION(7); /* export the function as "f" */
  *(p++) = 1; *(p++) = 1; *(p++) = 'f'; *(p++) = 0; *(p++) = 0;
  END_SECTION();

  START_SECTION(10);
  *(p++) = 1;
  p = put_uleb(p, STUB_BODY_LEN(st));
  memcpy(p, STUB_BODY(st), STUB_BODY_LEN(st)); p += STUB_BODY_LEN(st);
  END_SECTION();

# ifdef PTHREADS
  idx = (int)register_callable(bytes, (U32)(p - bytes), TO_VOIDP(vec));
  wasm32_callable_sync();
# else
  idx = wasm32_make_callable(bytes, (int)(p - bytes), TO_VOIDP(vec), wasm32_helpers);
  free(bytes);
  if (idx < 0)
    S_error_abort("wasm32: failed to instantiate callable");
# endif

  entry = Sunsigned((uptr)idx);
  Svector_set(vec, 2, entry);

  tc_mutex_acquire();
  S_G.foreign_callables = Scons(S_weak_cons(vec, entry), S_G.foreign_callables);
  dead = prune_callables();
  tc_mutex_release();

  /* free table slots of callables that are gone */
  for (; dead != Snil; dead = Scdr(dead)) {
# ifdef PTHREADS
    unregister_callable((U32)Sunsigned_value(Scar(dead)));
# else
    wasm32_free_callable((int)Sunsigned_value(Scar(dead)));
# endif
  }

  return vec;
}

ptr Sforeign_callable_code_object(void *addr) {
  ptr p, result = Sfalse;

  tc_mutex_acquire();

  for (p = S_G.foreign_callables; p != Snil; p = Scdr(p)) {
    ptr a = Scar(p);
    if (Sunsigned_value(Scdr(a)) == (uptr)TO_PTR(addr)) {
      result = Scar(a);
      break;
    }
  }

  tc_mutex_release();

  return result;
}

/* called with tc mutex; after every doubling of the callables list,
   removes callables that are gone, returning a list of their entry
   points */
static ptr prune_callables(void) {
  ptr dead = Snil;

  if (S_G.foreign_callables_fuel <= 0) {
    ptr p = S_G.foreign_callables, prev = (ptr)0;
    iptr count = 0;

    while (p != Snil) {
      ptr a = Scar(p);
      if (Scar(a) == Sbwp_object) {
        dead = Scons(Scdr(a), dead);
        p = Scdr(p);
        if (prev == (ptr)0)
          S_G.foreign_callables = p;
        else
          Sset_cdr(prev, p);
      } else {
        prev = p;
        p = Scdr(p);
        count++;
      }
    }
    S_G.foreign_callables_fuel = count;
  }

  S_G.foreign_callables_fuel--;

  return dead;
}

#else /* !WASM32 */

void S_pb_interp(ptr tc, void *bytecode) {
  machine_state * RESTRICT_PTR ms = (machine_state *)&PBREGS(tc, 0); /* assumes fields are together in `tc` */
  instruction_t *ip = (instruction_t *)bytecode, *next_ip, instr;
  int flag = 0;

  regs[0] = (uptr)tc;

  TRACE(printf("enter %p\n", ip), );

  while (1) {
    instr = *ip;
    next_ip = ip + 1;

    switch(INSTR_op(instr)) {
    case pb_nop:
      break;
    case pb_literal:
      regs[INSTR_di_dest(instr)] = (ptr)LOAD_UNALIGNED_UPTR(ip + 1);
#if ptr_bits == 64
      next_ip = ip + 3;
#else
      next_ip = ip + 2;
#endif
      break;
    case COMMON_INSTR(pb_mov16_pb_zero_bits_pb_shift0)
    case COMMON_INSTR(pb_mov16_pb_zero_bits_pb_shift1)
    case COMMON_INSTR(pb_mov16_pb_zero_bits_pb_shift2)
    case COMMON_INSTR(pb_mov16_pb_zero_bits_pb_shift3)
    case COMMON_INSTR(pb_mov16_pb_keep_bits_pb_shift0)
    case COMMON_INSTR(pb_mov16_pb_keep_bits_pb_shift1)
    case COMMON_INSTR(pb_mov16_pb_keep_bits_pb_shift2)
    case COMMON_INSTR(pb_mov16_pb_keep_bits_pb_shift3)
    case COMMON_INSTR(pb_mov_pb_i_i)
    case COMMON_INSTR(pb_mov_pb_d_d)
    case COMMON_INSTR(pb_mov_pb_i_d)
    case COMMON_INSTR(pb_mov_pb_d_i)
#if ptr_bits == 64
    case COMMON_INSTR(pb_mov_pb_i_bits_d_bits)
    case COMMON_INSTR(pb_mov_pb_d_bits_i_bits)
#else
    case COMMON_INSTR(pb_mov_pb_i_i_bits_d_bits)
    case COMMON_INSTR(pb_mov_pb_d_lo_bits_i_bits)
    case COMMON_INSTR(pb_mov_pb_d_hi_bits_i_bits)
#endif      
    case COMMON_INSTR(pb_mov_pb_s_d)
    case COMMON_INSTR(pb_mov_pb_d_s)
    case COMMON_INSTR(pb_mov_pb_d_s_d)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_add_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_add_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_sub_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_sub_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_mul_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_mul_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_div_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_div_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_and_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_and_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_ior_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_ior_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_xor_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_xor_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_lsl_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_lsl_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_lsr_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_lsr_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_asr_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_asr_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_lslo_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_no_signal_pb_lslo_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_signal_pb_add_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_signal_pb_add_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_signal_pb_sub_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_signal_pb_sub_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_signal_pb_mul_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_signal_pb_mul_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_signal_pb_subz_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_signal_pb_subz_pb_immediate)
    case COMMON_INSTR(pb_bin_op_pb_signal_pb_subp_pb_register)
    case COMMON_INSTR(pb_bin_op_pb_signal_pb_subp_pb_immediate)
    case COMMON_INSTR(pb_cmp_op_pb_eq_pb_register)
    case COMMON_INSTR(pb_cmp_op_pb_eq_pb_immediate)
    case COMMON_INSTR(pb_cmp_op_pb_lt_pb_register)
    case COMMON_INSTR(pb_cmp_op_pb_lt_pb_immediate)
    case COMMON_INSTR(pb_cmp_op_pb_gt_pb_register)
    case COMMON_INSTR(pb_cmp_op_pb_gt_pb_immediate)
    case COMMON_INSTR(pb_cmp_op_pb_le_pb_register)
    case COMMON_INSTR(pb_cmp_op_pb_le_pb_immediate)
    case COMMON_INSTR(pb_cmp_op_pb_ge_pb_register)
    case COMMON_INSTR(pb_cmp_op_pb_ge_pb_immediate)
    case COMMON_INSTR(pb_cmp_op_pb_ab_pb_register)
    case COMMON_INSTR(pb_cmp_op_pb_ab_pb_immediate)
    case COMMON_INSTR(pb_cmp_op_pb_bl_pb_register)
    case COMMON_INSTR(pb_cmp_op_pb_bl_pb_immediate)
    case COMMON_INSTR(pb_cmp_op_pb_cs_pb_register)
    case COMMON_INSTR(pb_cmp_op_pb_cs_pb_immediate)
    case COMMON_INSTR(pb_cmp_op_pb_cc_pb_register)
    case COMMON_INSTR(pb_cmp_op_pb_cc_pb_immediate)
    case COMMON_INSTR(pb_fp_bin_op_pb_add_pb_register)
    case COMMON_INSTR(pb_fp_bin_op_pb_sub_pb_register)
    case COMMON_INSTR(pb_fp_bin_op_pb_mul_pb_register)
    case COMMON_INSTR(pb_fp_bin_op_pb_div_pb_register)
    case COMMON_INSTR(pb_un_op_pb_not_pb_register)
    case COMMON_INSTR(pb_un_op_pb_not_pb_immediate)
    case COMMON_INSTR(pb_fp_un_op_pb_sqrt_pb_register)
    case COMMON_INSTR(pb_fp_cmp_op_pb_eq_pb_register)
    case COMMON_INSTR(pb_fp_cmp_op_pb_lt_pb_register)
    case COMMON_INSTR(pb_fp_cmp_op_pb_le_pb_register)
    case COMMON_INSTR(pb_rev_op_pb_int16_pb_register)
    case COMMON_INSTR(pb_rev_op_pb_uint16_pb_register)
    case COMMON_INSTR(pb_rev_op_pb_int32_pb_register)
    case COMMON_INSTR(pb_rev_op_pb_uint32_pb_register)
    case COMMON_INSTR(pb_rev_op_pb_int64_pb_register)
    case COMMON_INSTR(pb_ld_op_pb_int8_pb_register)
    case COMMON_INSTR(pb_ld_op_pb_int8_pb_immediate)
    case COMMON_INSTR(pb_ld_op_pb_uint8_pb_register)
    case COMMON_INSTR(pb_ld_op_pb_uint8_pb_immediate)
    case COMMON_INSTR(pb_ld_op_pb_int16_pb_register)
    case COMMON_INSTR(pb_ld_op_pb_int16_pb_immediate)
    case COMMON_INSTR(pb_ld_op_pb_uint16_pb_register)
    case COMMON_INSTR(pb_ld_op_pb_uint16_pb_immediate)
    case COMMON_INSTR(pb_ld_op_pb_int32_pb_register)
    case COMMON_INSTR(pb_ld_op_pb_int32_pb_immediate)
    case COMMON_INSTR(pb_ld_op_pb_uint32_pb_register)
    case COMMON_INSTR(pb_ld_op_pb_uint32_pb_immediate)
    case COMMON_INSTR(pb_ld_op_pb_int64_pb_register)
    case COMMON_INSTR(pb_ld_op_pb_int64_pb_immediate)
    case COMMON_INSTR(pb_ld_op_pb_double_pb_register)
    case COMMON_INSTR(pb_ld_op_pb_double_pb_immediate)
    case COMMON_INSTR(pb_ld_op_pb_single_pb_register)
    case COMMON_INSTR(pb_ld_op_pb_single_pb_immediate)
    case COMMON_INSTR(pb_st_op_pb_int8_pb_register)
    case COMMON_INSTR(pb_st_op_pb_int8_pb_immediate)
    case COMMON_INSTR(pb_st_op_pb_int16_pb_register)
    case COMMON_INSTR(pb_st_op_pb_int16_pb_immediate)
    case COMMON_INSTR(pb_st_op_pb_int32_pb_register)
    case COMMON_INSTR(pb_st_op_pb_int32_pb_immediate)
    case COMMON_INSTR(pb_st_op_pb_int64_pb_register)
    case COMMON_INSTR(pb_st_op_pb_int64_pb_immediate)
    case COMMON_INSTR(pb_st_op_pb_double_pb_register)
    case COMMON_INSTR(pb_st_op_pb_double_pb_immediate)
    case COMMON_INSTR(pb_st_op_pb_single_pb_register)
    case COMMON_INSTR(pb_st_op_pb_single_pb_immediate)
    case pb_b_op_pb_fals_pb_register:
      if (!flag) {
        next_ip = (instruction_t *)TO_VOIDP(regs[INSTR_dr_reg(instr)]);
        TRACE(printf("branch %p -> %p\n", ip, next_ip), { branch_from = ip; branch_to = next_ip; });
      }
      break;
    case pb_b_op_pb_fals_pb_immediate:
      if (!flag) {
        next_ip = (instruction_t *)TO_VOIDP((char *)next_ip + INSTR_i_imm(instr));
        TRACE(printf("branch %p -> %p\n", ip, next_ip), { branch_from = ip; branch_to = next_ip; });
      }
      break;
    case pb_b_op_pb_true_pb_register:
      if (flag) {
        next_ip = (instruction_t *)TO_VOIDP(regs[INSTR_dr_reg(instr)]);
        TRACE(printf("branch %p -> %p\n", ip, next_ip), { branch_from = ip; branch_to = next_ip; });
      }
      break;
    case pb_b_op_pb_true_pb_immediate:
      if (flag) {
        next_ip = (instruction_t *)TO_VOIDP((char *)next_ip + INSTR_i_imm(instr));
        TRACE(printf("branch %p -> %p\n", ip, next_ip), { branch_from = ip; branch_to = next_ip; });
      }
      break;
    case pb_b_op_pb_always_pb_register:
      next_ip = (instruction_t *)TO_VOIDP(regs[INSTR_dr_reg(instr)]);
      TRACE(printf("jump %p -> %p\n", ip, next_ip), { jump_from = ip; jump_to = next_ip; });
      break;
    case pb_b_op_pb_always_pb_immediate:
      next_ip = (instruction_t *)TO_VOIDP((char *)next_ip + INSTR_i_imm(instr));
      TRACE(printf("jump %p -> %p\n", ip, next_ip), { jump_from = ip; jump_to = next_ip; });
      break;
    case pb_bs_op_pb_register:
      next_ip = (instruction_t *)TO_VOIDP(geti_pb_bs_op_pb_register_addr(instr));
      TRACE(printf("jump %p -> %p\n", ip, next_ip), { jump_from = ip; jump_to = next_ip; });
      break;
    case pb_bs_op_pb_immediate:
      next_ip = (instruction_t *)TO_VOIDP(geti_pb_bs_op_pb_immediate_addr(instr));
      TRACE(printf("jump %p -> %p\n", ip, next_ip), { jump_from = ip; jump_to = next_ip; });
      break;
    case pb_return:
      return; /* <--- not break */
    case pb_adr:
      regs[INSTR_adr_dest(instr)] = (uptr)TO_PTR(next_ip) + (INSTR_adr_imm(instr) << 2);
      break;
    case pb_interp:
      {
        void *code = TO_VOIDP(regs[INSTR_d_dest(instr)]);
        TRACE(printf("interp %p -> %p\n", ip, code), { interp_from = ip; interp_to = (instruction_t *)regs[0]; });
        S_pb_interp((ptr)regs[0], code);
      }
      break;
    case pb_call:
      {
        void *proc = TO_VOIDP(regs[INSTR_dri_dest(instr)]);
        TRACE(printf("call %p -> %p %x\n", ip, proc, INSTR_dri_imm(instr)), { call_from = ip; call_to = proc; });
        switch (INSTR_dri_imm(instr)) {
        case pb_call_void:
          ((pb_void_t)proc)();
          break;
        case pb_call_void_uptr:
          ((pb_void_uptr_t)proc)(regs[Carg1]);
          break;
        case pb_call_void_int32:
          ((pb_void_int32_t)proc)((int32_t)regs[Carg1]);
          break;
        case pb_call_void_uint32:
          ((pb_void_uint32_t)proc)((uint32_t)regs[Carg1]);
          break;
        case pb_call_void_voids:
          ((pb_void_voids_t)proc)(TO_VOIDP(regs[Carg1]));
          break;
        case pb_call_void_uptr_uint32:
          ((pb_void_uptr_uint32_t)proc)(regs[Carg1], (uint32_t)regs[Carg2]);
          break;
        case pb_call_void_int32_uptr:
          ((pb_void_int32_uptr_t)proc)((int32_t)regs[Carg1], regs[Carg2]);
          break;
        case pb_call_void_int32_voids:
          ((pb_void_int32_voids_t)proc)((int32_t)regs[Carg1], TO_VOIDP(regs[Carg2]));
          break;
        case pb_call_void_uptr_voids:
          ((pb_void_uptr_voids_t)proc)(regs[Carg1], TO_VOIDP(regs[Carg2]));
          break;
        case pb_call_void_int32_int32:
          ((pb_void_int32_int32_t)proc)((int32_t)regs[Carg1], (int32_t)regs[Carg2]);
          break;
        case pb_call_void_uint32_uint32:
          ((pb_void_uint32_uint32_t)proc)((uint32_t)regs[Carg1], (uint32_t)regs[Carg2]);
          break;
        case pb_call_void_uptr_uptr:
          ((pb_void_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2]);
          break;
        case pb_call_void_voids_voids:
          ((pb_void_voids_voids_t)proc)(TO_VOIDP(regs[Carg1]), TO_VOIDP(regs[Carg2]));
          break;
        case pb_call_void_uptr_uptr_uptr:
          ((pb_void_uptr_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2], regs[Carg3]);
          break;
        case pb_call_void_uptr_uptr_uptr_uptr_uptr:
          ((pb_void_uptr_uptr_uptr_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2], regs[Carg3],
                                                     regs[Carg4], regs[Carg5]);
          break;
        case pb_call_int32:
          regs[Cretval] = ((pb_int32_t)proc)();
          break;
        case pb_call_int32_uptr:
          regs[Cretval] = ((pb_int32_uptr_t)proc)(regs[Carg1]);
          break;
        case pb_call_int32_voids:
          regs[Cretval] = ((pb_int32_voids_t)proc)(TO_VOIDP(regs[Carg1]));
          break;
        case pb_call_int32_uptr_int32:
          regs[Cretval] = ((pb_int32_uptr_int32_t)proc)(regs[Carg1], (int32_t)regs[Carg2]);
          break;
        case pb_call_int32_uptr_uptr:
          regs[Cretval] = ((pb_int32_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2]);
          break;
        case pb_call_int32_uptr_uptr_uptr:
          regs[Cretval] = ((pb_int32_uptr_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2], regs[Carg3]);
          break;
        case pb_call_int32_int32_int32:
          regs[Cretval] = ((pb_int32_int32_int32_t)proc)((int32_t)regs[Carg1], (int32_t)regs[Carg2]);
          break;
        case pb_call_int32_voids_int32:
          regs[Cretval] = ((pb_int32_voids_int32_t)proc)(TO_VOIDP(regs[Carg1]), (int32_t)regs[Carg2]);
          break;
        case pb_call_int32_int32_voids:
          regs[Cretval] = ((pb_int32_int32_voids_t)proc)((int32_t)regs[Carg1], TO_VOIDP(regs[Carg2]));
          break;
        case pb_call_int32_double_double_double_double_double_double:
          regs[Cretval] = ((pb_int32_double_double_double_double_double_double_t)proc)(fpregs[Cfparg1], fpregs[Cfparg2], fpregs[Cfparg3],
                                                                                       fpregs[Cfparg4], fpregs[Cfparg5], fpregs[Cfparg6]);
          break;
        case pb_call_uint32:
          regs[Cretval] = ((pb_uint32_t)proc)();
          break;
        case pb_call_double_double:
          fpregs[Cfpretval] = ((pb_double_double_t)proc)(fpregs[Cfparg1]);
          break;
        case pb_call_double_uptr:
          fpregs[Cfpretval] = ((pb_double_uptr_t)proc)(regs[Carg1]);
          break;
#ifdef pb_call_double_double_double_double
        case pb_call_double_double_double_double:
          fpregs[Cfpretval] = ((pb_double_double_double_double_t)proc)(fpregs[Cfparg1], fpregs[Cfparg2], fpregs[Cfparg3]);
          break;
#endif
        case pb_call_double_double_double:
          fpregs[Cfpretval] = ((pb_double_double_double_t)proc)(fpregs[Cfparg1], fpregs[Cfparg2]);
          break;
        case pb_call_int32_int32:
          regs[Cretval] = ((pb_int32_int32_t)proc)((int32_t)regs[Carg1]);
          break;
        case pb_call_int32_int32_uptr:
          regs[Cretval] = ((pb_int32_int32_uptr_t)proc)((int32_t)regs[Carg1], regs[Carg2]);
          break;
        case pb_call_int32_voids_voids_voids_voids_uptr:
          regs[Cretval] = ((pb_int32_voids_voids_voids_voids_uptr_t)proc)(TO_VOIDP(regs[Carg1]), TO_VOIDP(regs[Carg2]), TO_VOIDP(regs[Carg3]),
                                                                          TO_VOIDP(regs[Carg4]), regs[Carg5]);
          break;
        case pb_call_uptr:
          regs[Cretval] = ((pb_uptr_t)proc)();
          break;
        case pb_call_uptr_uptr:
          regs[Cretval] = ((pb_uptr_uptr_t)proc)(regs[Carg1]);
          break;
        case pb_call_uptr_int32:
          regs[Cretval] = ((pb_uptr_int32_t)proc)((int32_t)regs[Carg1]);
          break;
        case pb_call_uptr_voids:
          regs[Cretval] = ((pb_uptr_voids_t)proc)(TO_VOIDP(regs[Carg1]));
          break;
        case pb_call_uptr_uptr_uptr:
          regs[Cretval] = ((pb_uptr_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2]);
          break;
        case pb_call_uptr_uptr_int32:
          regs[Cretval] = ((pb_uptr_uptr_int32_t)proc)(regs[Carg1], (int32_t)regs[Carg2]);
          break;
        case pb_call_uptr_uptr_int64:
#if ptr_bits == 64
          regs[Cretval] = ((pb_uptr_uptr_int64_t)proc)(regs[Carg1], regs[Carg2]);
#else
          regs[Cretval] = ((pb_uptr_uptr_int64_t)proc)(regs[Carg1], regs[Carg2] | ((int64_t)regs[Carg3] << 32));
#endif
          break;
        case pb_call_uptr_int32_uptr:
          regs[Cretval] = ((pb_uptr_int32_uptr_t)proc)((int32_t)regs[Carg1], regs[Carg2]);
          break;
        case pb_call_uptr_voids_uptr:
          regs[Cretval] = ((pb_uptr_voids_uptr_t)proc)(TO_VOIDP(regs[Carg1]), regs[Carg2]);
          break;
        case pb_call_uptr_uptr_voids:
          regs[Cretval] = ((pb_uptr_uptr_voids_t)proc)(regs[Carg1], TO_VOIDP(regs[Carg2]));
          break;
        case pb_call_uptr_voids_int32:
          regs[Cretval] = ((pb_uptr_voids_int32_t)proc)(TO_VOIDP(regs[Carg1]), (int32_t)regs[Carg2]);
          break;
        case pb_call_uptr_voids_voids:
          regs[Cretval] = ((pb_uptr_voids_voids_t)proc)(TO_VOIDP(regs[Carg1]), TO_VOIDP(regs[Carg2]));
          break;
        case pb_call_uptr_uptr_int32_int32:
          regs[Cretval] = ((pb_uptr_uptr_int32_int32_t)proc)(regs[Carg1], (int32_t)regs[Carg2], (int32_t)regs[Carg3]);
          break;
        case pb_call_uptr_voids_int32_int32:
          regs[Cretval] = ((pb_uptr_voids_int32_int32_t)proc)(TO_VOIDP(regs[Carg1]), (int32_t)regs[Carg2], (int32_t)regs[Carg3]);
          break;
        case pb_call_uptr_voids_uptr_uptr:
          regs[Cretval] = ((pb_uptr_voids_uptr_uptr_t)proc)(TO_VOIDP(regs[Carg1]), regs[Carg2], regs[Carg3]);
          break;
        case pb_call_uptr_uptr_uptr_int32:
          regs[Cretval] = ((pb_uptr_uptr_uptr_int32_t)proc)(regs[Carg1], regs[Carg2], (int32_t)regs[Carg3]);
          break;
        case pb_call_uptr_uptr_uptr_uptr:
          regs[Cretval] = ((pb_uptr_uptr_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2], regs[Carg3]);
          break;
        case pb_call_uptr_int32_int32_uptr:
          regs[Cretval] = ((pb_uptr_int32_int32_uptr_t)proc)((int32_t)regs[Carg1], (int32_t)regs[Carg2], regs[Carg3]);
          break;
        case pb_call_uptr_int32_uptr_uptr_uptr:
          regs[Cretval] = ((pb_uptr_int32_uptr_uptr_uptr_t)proc)((int32_t)regs[Carg1], regs[Carg2], regs[Carg3],
                                                                 regs[Carg4]);
          break;
        case pb_call_uptr_uptr_uptr_uptr_uptr:
          regs[Cretval] = ((pb_uptr_uptr_uptr_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2], regs[Carg3],
                                                                regs[Carg4]);
          break;
        case pb_call_uptr_int32_int32_uptr_uptr:
          regs[Cretval] = ((pb_uptr_int32_int32_uptr_uptr_t)proc)((int32_t)regs[Carg1], (int32_t)regs[Carg2], regs[Carg3],
                                                                  regs[Carg4]);
          break;
        case pb_call_uptr_int32_int32_int32_uptr:
          regs[Cretval] = ((pb_uptr_int32_int32_int32_uptr_t)proc)((int32_t)regs[Carg1], (int32_t)regs[Carg2], (int32_t)regs[Carg3],
                                                                   regs[Carg4]);
          break;
        case pb_call_uptr_int32_voids_uptr_uptr:
          regs[Cretval] = ((pb_uptr_int32_voids_uptr_uptr_t)proc)((int32_t)regs[Carg1], TO_VOIDP(regs[Carg2]), regs[Carg3],
                                                                  regs[Carg4]);
          break;
        case pb_call_uptr_uptr_uptr_uptr_uptr_int32:
          regs[Cretval] = ((pb_uptr_uptr_uptr_uptr_uptr_int32_t)proc)(regs[Carg1], regs[Carg2], regs[Carg3],
                                                                      regs[Carg4], (int32_t)regs[Carg5]);
          break;
        case pb_call_uptr_uptr_uptr_uptr_uptr_uptr:
          regs[Cretval] = ((pb_uptr_uptr_uptr_uptr_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2], regs[Carg3],
                                                                     regs[Carg4], regs[Carg5]);
          break;
        case pb_call_uptr_voids_voids_voids_voids_uptr:
          regs[Cretval] = ((pb_uptr_voids_voids_voids_voids_uptr_t)proc)(TO_VOIDP(regs[Carg1]), TO_VOIDP(regs[Carg2]), TO_VOIDP(regs[Carg3]),
                                                                         TO_VOIDP(regs[Carg4]), regs[Carg5]);
          break;
        case pb_call_uptr_uptr_int32_uptr_uptr_uptr_uptr:
          regs[Cretval] = ((pb_uptr_uptr_int32_uptr_uptr_uptr_uptr_t)proc)(regs[Carg1], (int32_t)regs[Carg2], regs[Carg3],
                                                                           regs[Carg4], regs[Carg5], regs[Carg6]);
          break;
        case pb_call_uptr_uptr_uptr_uptr_uptr_uptr_uptr:
          regs[Cretval] = ((pb_uptr_uptr_uptr_uptr_uptr_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2], regs[Carg3],
                                                                          regs[Carg4], regs[Carg5], regs[Carg6]);
          break;
        case pb_call_uptr_uptr_uptr_uptr_uptr_uptr_uptr_int32:
          regs[Cretval] = ((pb_uptr_uptr_uptr_uptr_uptr_uptr_uptr_int32_t)proc)(regs[Carg1], regs[Carg2], regs[Carg3],
                                                                                regs[Carg4], regs[Carg5], regs[Carg6],
                                                                                (int32_t)regs[Carg7]);
          break;
        case pb_call_uptr_uptr_uptr_uptr_uptr_uptr_uptr_uptr:
          regs[Cretval] = ((pb_uptr_uptr_uptr_uptr_uptr_uptr_uptr_uptr_t)proc)(regs[Carg1], regs[Carg2], regs[Carg3],
                                                                               regs[Carg4], regs[Carg5], regs[Carg6],
                                                                               regs[Carg7]);
          break;
        case pb_call_uptr_double_double_double_double_double_double:
          regs[Cretval] = ((pb_uptr_double_double_double_double_double_double_t)proc)(fpregs[Cfparg1], fpregs[Cfparg2], fpregs[Cfparg3],
                                                                                      fpregs[Cfparg4], fpregs[Cfparg5], fpregs[Cfparg6]);
          break;
        case pb_call_voids:
          regs[Cretval] = TO_PTR(((pb_voids_t)proc)());
          break;
        case pb_call_voids_uptr:
          regs[Cretval] = TO_PTR(((pb_voids_uptr_t)proc)(regs[Carg1]));
          break;
        default:
          S_error_abort("unsupported call prototype");
          break;
        }
      }
      break;
    case COMMON_INSTR(pb_inc_pb_register)
    case COMMON_INSTR(pb_inc_pb_immediate)
    case COMMON_INSTR(pb_lock)
    case COMMON_INSTR(pb_cas)
    case COMMON_INSTR(pb_fence_pb_fence_store_store)
    case COMMON_INSTR(pb_fence_pb_fence_acquire)
    case COMMON_INSTR(pb_fence_pb_fence_release)
    case COMMON_INSTR(pb_call_arena_in)
    case COMMON_INSTR(pb_fp_call_arena_in)
    case COMMON_INSTR(pb_call_arena_out)
    case COMMON_INSTR(pb_fp_call_arena_out)
    case COMMON_INSTR(pb_stack_call)
    case pb_chunk:
      next_ip = TO_VOIDP((chunks[INSTR_ii_high(instr)])(ms, TO_PTR(ip), INSTR_ii_low(instr)));
      break;
    default:
      S_error_abort("illegal pb instruction");
      break;
    }
    ip = next_ip;
  }
}

#endif /* !WASM32 */

ptr *S_get_call_arena(ptr tc) {
  return &PBCALLARENA(tc, 0);
}

#if defined(PTHREADS)
void S_pb_spinlock(void *addr) {
  while (1) {
    if (COMPARE_AND_SWAP_PTR(addr, TO_VOIDP(0), TO_VOIDP(1)))
      break;
  }
}

int S_pb_locked_adjust(void *addr, int delta) {
  while (1) {
    uptr oldv = *(uptr *)addr;
    uptr newv = oldv + delta;
    if (COMPARE_AND_SWAP_PTR(addr, TO_VOIDP(oldv), TO_VOIDP(newv)))
      return newv == 0;
  }
}
#endif

#endif
