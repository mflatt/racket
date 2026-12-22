/* For use by a C file that is supplied to `configure` for an Emscripten
   build with `--enable-emforeign=<file>`. The file must define
   `racket_em_init_foreign`, which is called once during startup, before
   any Racket code runs. */

#ifndef RACKET_EM_FOREIGN_H
#define RACKET_EM_FOREIGN_H

/* "scheme.h" cannot be included twice */
#ifndef Snil
# include "scheme.h"
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* Defined by the supplied file. It should call

     Sforeign_symbol("<name>", (void *)<name>);

   for each function or variable that is linked into Racket and that
   should be accessible by name, either through `ffi-lib` or through
   Chez Scheme's `foreign-procedure`. */
void racket_em_init_foreign(void);

/* Can be called by `racket_em_init_foreign` to declare that a library
   is linked into Racket, so that `ffi-lib` succeeds for the library.
   For example, declaring "libcairo" covers "libcairo", "libcairo.so",
   and "libcairo.so.2", but not a path that has a directory. All such
   libraries share a namespace with each other and `(ffi-lib #f)`. The
   `name` string must not be deallocated or changed. */
void racket_em_builtin_library(const char *name);

#ifdef __cplusplus
}
#endif

#endif
