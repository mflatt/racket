/* foreign.c
 * Copyright 1984-2017 Cisco Systems, Inc.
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

#define debug(y) /* (void)printf(y) *//* uncomment printf for debug */
/* #define UNLINK(x) 0 *//* uncomment #define to preserve temp files */


#include "system.h"

/* we can now return arbitrary values (aligned or not)
 * since the garbage collector ignores addresses outside of the heap
 * or within foreign segments */
#define ptr_to_addr(p) TO_VOIDP(p)
#define addr_to_ptr(a) TO_PTR(a)

/* an address stored in a table is kept as an exact integer, because a
 * raw address could be the same as `forward_marker`; that happens with
 * Emscripten, where a function pointer is a small index */
#define addr_to_entry(a) Sunsigned((uptr)TO_PTR(a))
#define entry_to_ptr(e) TO_PTR(Sunsigned_value(e))

/* a shared object's handle is not necessarily an address, so it could
 * look like a pointer into the heap; keep it as an exact integer */
#define ptr_to_handle(p) TO_VOIDP(Sunsigned_value(p))
#define handle_to_ptr(h) Sunsigned((uptr)TO_PTR(h))

/* buckets should be prime */
#define buckets 457
#define multiplier 3

#define ptrhash(x) ((uptr)x % buckets)

#ifdef LOAD_SHARED_OBJECT
#if defined(HPUX)
#include <dl.h>
#define dlopen(path,flags) (void *)shl_load(path, BIND_IMMEDIATE, 0L)
#define s_dlerror() Sstring_utf8(strerror(errno), -1)
#elif defined(WIN32)
#define dlopen(path,flags) S_ntdlopen(path)
#define dlsym(h,s) S_ntdlsym(h,s)
#define s_dlerror() S_ntdlerror()
#else
#include <dlfcn.h>
#if defined(__EMSCRIPTEN__) && defined(PTHREADS) && defined(EMSCRIPTEN_SUSPEND)
/* see `em_dlopen` below */
#define EM_DL_VIA_MAIN
static void *em_dlopen(const char *path, int flags);
static void *em_dlsym(void *handle, const char *name);
static const char *em_dlerror(void);
#define dlopen(path,flags) em_dlopen(path,flags)
#define dlsym(h,s) em_dlsym(h,s)
#define s_dlerror() Sstring_utf8(em_dlerror(), -1)
#else
#define s_dlerror() Sstring_utf8(dlerror(), -1)
#endif
#ifndef RTLD_NOW
#define RTLD_NOW 2
#endif /* RTLD_NOW */
#endif /* machine types */
#endif /* LOAD_SHARED_OBJECT */

/* locally defined functions */
static iptr symhash(const char *s);
static ptr lookup_static(const char *s);
#ifdef LOAD_SHARED_OBJECT
static ptr lookup_dynamic(const char *s, ptr tbl);
#endif
static ptr lookup_address(const char *s);
static ptr lookup(const char *s);
static ptr remove_foreign_entry(const char *s);
static ptr lookup_foreign_entry(const char *s);
static ptr foreign_entries(void);
static ptr foreign_static_table(void);
static ptr foreign_dynamic_table(void);
static ptr bvstring(const char *s);

#ifdef LOAD_SHARED_OBJECT
static void load_shared_object(const char *path);
#endif /* LOAD_SHARED_OBJECT */

#ifdef EM_DL_VIA_MAIN
/* Every thread has its own WebAssembly instances and function table, so
   `dlopen` (and `dlsym`, when it adds to the function table) waits
   until all other threads catch up. A thread catches up when it blocks
   or returns to its JavaScript event loop, but when the request is from
   a thread other than the main one, Emscripten's implementation relies
   on promises that are resolved by the main thread's event loop. Since
   the main thread might be blocked, such as in `condition-wait`, that
   can deadlock. A blocked main thread does run functions that are
   proxied to it from C, however, and requests from the main thread do
   not depend on its event loop, so send all requests there. The main
   thread also runs proxied functions while it waits for other threads
   to catch up, so `em_dl_mutex` prevents a nested request, which would
   deadlock on a non-recursive lock in Emscripten's implementation. */
#include <emscripten/proxying.h>
#include <emscripten/threading.h>

typedef struct {
  int is_open, flags;
  const char *str; /* path or symbol name */
  void *handle, *result;
  char *error;
} em_dl_request;

static s_thread_mutex_t em_dl_mutex = PTHREAD_MUTEX_INITIALIZER;
static __thread char *em_dl_error; /* from the most recent failure in this thread */

static void em_dl_run(void *_r) {
  em_dl_request *r = (em_dl_request *)_r;
  /* parentheses avoid the macros */
  r->result = (r->is_open ? (dlopen)(r->str, r->flags) : (dlsym)(r->handle, r->str));
  if (r->result == NULL) {
    /* `dlerror` is specific to a thread */
    const char *e = dlerror();
    r->error = (e ? strdup(e) : NULL);
  }
}

static void *em_dl_request_result(em_dl_request *r) {
  r->result = NULL;
  r->error = NULL;
  s_thread_mutex_lock(&em_dl_mutex);
  if (emscripten_is_main_runtime_thread())
    em_dl_run(r);
  else
    (void)emscripten_proxy_sync(emscripten_proxy_get_system_queue(),
                                emscripten_main_runtime_thread_id(),
                                em_dl_run, r);
  s_thread_mutex_unlock(&em_dl_mutex);
  if (r->result == NULL) {
    free(em_dl_error);
    em_dl_error = r->error;
  }
  return r->result;
}

static void *em_dlopen(const char *path, int flags) {
  em_dl_request r;
  r.is_open = 1;
  r.flags = flags;
  r.str = path;
  r.handle = NULL;
  return em_dl_request_result(&r);
}

static void *em_dlsym(void *handle, const char *name) {
  em_dl_request r;
  r.is_open = 0;
  r.flags = 0;
  r.str = name;
  r.handle = handle;
  return em_dl_request_result(&r);
}

static const char *em_dlerror(void) {
  return em_dl_error ? em_dl_error : "unknown error";
}
#endif /* EM_DL_VIA_MAIN */

#ifdef HPUX
void *proc2entry(void *f, ptr name) {
   if (((uptr)f & 2) == 0)
      if (name == NULL)
         S_error("Sforeign_symbol", "invalid entry");
      else
         S_error1("Sforeign_symbol", "invalid entry for ~s", name);
   return (void *)((uptr)f & ~0x3);
}
#endif /* HPUX */

static ptr bvstring(const char *s) {
  iptr n = strlen(s) + 1;
  ptr x = S_bytevector(n);
  memcpy(&BVIT(x, 0), s, n);
  return x;
}

/* multiplier weights each character, h = n factors in the length */
static iptr symhash(const char *s) {
  uptr n, h;

  h = n = strlen(s);
  while (n--) h = h * multiplier + *s++;
  return (h & 0x7fffffff) % buckets;
}

static ptr lookup_static(const char *s) {
  iptr b; ptr p;

  b = symhash(s);
  for (p = Svector_ref(S_G.foreign_static, b); p != Snil; p = Scdr(p))
    if (strcmp(s, (char *)&BVIT(Scar(Scar(p)),0)) == 0)
       return entry_to_ptr(Scdr(Scar(p)));

  return addr_to_ptr(0);
}

#ifdef LOAD_SHARED_OBJECT
#define LOOKUP_DYNAMIC
static ptr lookup_dynamic(const char *s, ptr tbl) {
    ptr p;

    for (p = tbl; p != Snil; p = Scdr(p)) {

#ifdef HPUX
        void *value = NULL;
        shl_t handle = (shl_t)ptr_to_handle(Scar(p));

        /*
         * With NULL path, use RTLD_SELF to act like dlopen(NULL, ...)
         * See: https://docstore.mik.ua/manuals/hp-ux/en/B2355-60130/dlsym.3C.html
         */
        if (!handle)
            handle = (void*)RTLD_SELF;

        if (shl_findsym(&handle, s, TYPE_PROCEDURE, &value) == 0)
           return addr_to_ptr(proc2entry(value, NULL));
#else /* HPUX */
        void *value;
        void *handle = ptr_to_handle(Scar(p));

#ifdef WIN32
        if (!handle) {
            HMODULE *modules = S_enum_process_modules();
            if (modules) {
                HMODULE *m;
                for (m = modules; *m; ++m) {
                    value = dlsym(*m, s);
                    if (value != NULL) break;
                }
                free(modules);
                if (value != NULL)
                    return addr_to_ptr(value);
            }
        } else
#endif /* WIN32 */
        {
            value = dlsym(handle, s);
            if (value != NULL) return addr_to_ptr(value);
        }
#endif /* HPUX */
    }

    return addr_to_ptr(0);
}
#endif /* LOAD_SHARED_OBJECT */

static ptr lookup_address(const char *s) {
#ifdef LOOKUP_DYNAMIC
    ptr x = lookup_dynamic(s, S_foreign_dynamic);
    if (x != addr_to_ptr(0)) return x;
#endif /* LOOKUP_DYNAMIC */

    return lookup_static(s);
}

/* Returns NULL if there is no entry. Does not allocate. */
void *Sforeign_lookup(const char *s) {
    return ptr_to_addr(lookup_address(s));
}

static ptr lookup(const char *s) {
    iptr b; ptr p;
    ptr x;

    x = lookup_address(s);
    if (x == addr_to_ptr(0)) return x;

    tc_mutex_acquire();

    b = ptrhash(x);
    for (p = Svector_ref(S_G.foreign_names, b); p != Snil; p = Scdr(p)) {
      if (entry_to_ptr(Scar(Scar(p))) == x) {
        SETCDR(Scar(p),bvstring(s));
        goto quit;
      }
    }
    SETVECTIT(S_G.foreign_names, b, Scons(Scons(addr_to_entry(x),bvstring(s)),
                                      Svector_ref(S_G.foreign_names, b)));

quit:
    tc_mutex_release();
    return x;
}

void Sforeign_symbol(const char *s, void *v) {
    iptr b; ptr x;

    tc_mutex_acquire();

#ifdef HPUX
    v = proc2entry(v,name);
#endif

    if ((x = lookup(s)) == addr_to_ptr(0)) {
        b = symhash(s);
        SETVECTIT(S_G.foreign_static, b, Scons(Scons(bvstring(s), addr_to_entry(v)),
                                          Svector_ref(S_G.foreign_static, b)));
    } else if (ptr_to_addr(x) != v)
        S_error1("Sforeign_symbol", "duplicate symbol entry for ~s", Sstring_utf8(s, -1));

    tc_mutex_release();
}

/* like Sforeign_symbol except it silently redefines the symbol
   if it's already in S_G.foreign_static */
void Sregister_symbol(const char *s, void *v) {
  iptr b; ptr p;

  tc_mutex_acquire();

  b = symhash(s);
  for (p = Svector_ref(S_G.foreign_static, b); p != Snil; p = Scdr(p))
    if (strcmp(s, (char *)&BVIT(Scar(Scar(p)),0)) == 0) {
       SETCDR(Scar(p), addr_to_entry(v));
       goto quit;
    }
  SETVECTIT(S_G.foreign_static, b, Scons(Scons(bvstring(s), addr_to_entry(v)),
                                      Svector_ref(S_G.foreign_static, b)));

 quit:
  tc_mutex_release();
}

static ptr remove_foreign_entry(const char *s) {
    iptr b;
    ptr tbl, p1, p2;

    tc_mutex_acquire();

    b = symhash(s);
    tbl = S_G.foreign_static;
    p1 = Snil;
    p2 = Svector_ref(tbl, b);
    for (; p2 != Snil; p1 = p2, p2 = Scdr(p2)) {
        if (strcmp(s, (char *)&BVIT(Scar(Scar(p2)), 0)) == 0) {
            if (p1 == Snil) {
                SETVECTIT(tbl, b, Scdr(p2))
            } else {
                SETCDR(p1, Scdr(p2))
            }
            tc_mutex_release();
            return Strue;
        }
    }
    tc_mutex_release();
    return Sfalse;
}

#ifdef LOAD_SHARED_OBJECT
static void load_shared_object(const char *path) {
    void *handle;

    tc_mutex_acquire();

#if defined(WIN32) || defined(HPUX)
    if (!path) {
        handle = NULL;
    } else
#endif /* machine types */
    {
#if defined(__EMSCRIPTEN__)
        /* Emscripten's `dlopen` can fall back to fetching a file that
           is not in the virtual filesystem, and that fetch fails with
           a JavaScript exception instead of returning NULL */
        if (path && (access(path, R_OK) != 0))
            S_error2("", "(while loading ~a) ~a", Sstring_utf8(path, -1), Sstring_utf8(strerror(errno), -1));
#endif
        handle = dlopen(path, RTLD_NOW);
        if (handle == (void *)NULL)
            S_error2("", "(while loading ~a) ~a", Sstring_utf8(path, -1), s_dlerror());
    }

    S_foreign_dynamic = Scons(handle_to_ptr(handle), S_foreign_dynamic);

    tc_mutex_release();

    return;
}
#endif /* LOAD_SHARED_OBJECT */

void S_foreign_entry(void) {
    ptr tc = get_thread_context();
    ptr name, x, bvname;
    iptr i, n;

    name = AC0(tc);
    if (Sfixnump(name) || Sbignump(name)) {
        AC0(tc) = (ptr)Sinteger_value(name);
        return;
    }

    if (!(Sstringp(name))) {
        S_error1("foreign-procedure", "invalid foreign procedure handle ~s", name);
    }

    n = Sstring_length(name);
    bvname = S_bytevector(n + 1);
    for (i = 0; i != n; i += 1) {
      int k = Sstring_ref(name, i);
      if (k >= 256) k = '?';
      BVIT(bvname, i) = k;
    }
    BVIT(bvname, n) = 0;

    if ((x = lookup((char *)&BVIT(bvname, 0))) == addr_to_ptr(0)) {
        S_error1("foreign-procedure", "no entry for ~s", name);
    }

    AC0(tc) = x;
}

static ptr lookup_foreign_entry(const char *s) {
  return lookup(s);
}

static ptr foreign_entries(void) {
    iptr b; ptr p, entries;

    entries = Snil;

    for (b = 0; b < buckets; b++)
        for (p = Svector_ref(S_G.foreign_static, b); p != Snil; p = Scdr(p))
            entries = Scons(Sstring_utf8((char *)&BVIT(Scar(Scar(p)), 0), -1), entries);

    return entries;
}

static ptr foreign_static_table(void) { return S_G.foreign_static; }
#ifdef LOAD_SHARED_OBJECT
static ptr foreign_dynamic_table(void) { return S_foreign_dynamic; }
#else
static ptr foreign_dynamic_table(void) { return Sfalse; }
#endif /* LOAD_SHARED_OBJECT */

static octet *foreign_address_name(ptr addr) {
  iptr b; ptr p;

  b = ptrhash(addr);
  for (p = Svector_ref(S_G.foreign_names, b); p != Snil; p = Scdr(p))
    if (entry_to_ptr(Scar(Scar(p))) == addr)
       return &BVIT(Scdr(Scar(p)),0);

  return NULL;
}

void S_foreign_init(void) {
  if (S_boot_time) {
    S_protect(&S_G.foreign_static);
    S_G.foreign_static = S_vector(buckets);
    {iptr i; for (i = 0; i < buckets; i++) INITVECTIT(S_G.foreign_static,i) = Snil;}

    S_protect(&S_G.foreign_names);
    S_G.foreign_names = S_vector(buckets);
    {iptr i; for (i = 0; i < buckets; i++) INITVECTIT(S_G.foreign_names,i) = Snil;}

#ifdef LOAD_SHARED_OBJECT
    S_protect(&S_foreign_dynamic);
    S_foreign_dynamic = Snil;
    Sforeign_symbol("(cs)load_shared_object", (void *)load_shared_object);
#endif /* LOAD_SHARED_OBJECT */

    Sforeign_symbol("(cs)lookup_foreign_entry", (void *)lookup_foreign_entry);
    Sforeign_symbol("(cs)remove_foreign_entry", (void *)remove_foreign_entry);
    Sforeign_symbol("(cs)foreign_entries", (void *)foreign_entries);
    Sforeign_symbol("(cs)foreign_static_table", (void *)foreign_static_table);
    Sforeign_symbol("(cs)foreign_dynamic_table", (void *)foreign_dynamic_table);
    Sforeign_symbol("(cs)foreign_address_name", (void *)foreign_address_name);
  }

#ifdef LOAD_SHARED_OBJECT
  S_foreign_dynamic = Snil;
#endif /* LOAD_SHARED_OBJECT */
}
