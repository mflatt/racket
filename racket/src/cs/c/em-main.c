/* Entry point for an Emscripten build of Racket, used instead of
   "main.c". Boot files and collections are embedded in the executable
   as files in Emscripten's virtual filesystem, so there's no need to
   find them relative to the executable. The paths here must match the
   ones in "em-content.rkt" and "build.zuo". */

#include <string.h>
#ifdef __EMSCRIPTEN_PTHREADS__
# include <stdlib.h>
# include <pthread.h>
# include <emscripten.h>
#endif

#define BOOT_EXTERN extern
#include "boot.h"

extern void racket_em_console_init(void);

#ifdef __EMSCRIPTEN_PTHREADS__

/* Allocator for function-table slots that are used by libffi callbacks;
   see "em-table.js". Slots are numbered from 1 to `limit`-1. */

static pthread_mutex_t slot_lock = PTHREAD_MUTEX_INITIALIZER;
static int next_slot = 1;                       /* never used before */
static int *free_slots = NULL, free_count = 0;  /* available for reuse */

EMSCRIPTEN_KEEPALIVE int racket_em_alloc_table_slot(int limit) {
  int slot = 0;

  pthread_mutex_lock(&slot_lock);
  if (!free_slots)
    free_slots = malloc(limit * sizeof(int));
  if (free_count > 0)
    slot = free_slots[--free_count];
  else if (free_slots && (next_slot < limit))
    slot = next_slot++;
  pthread_mutex_unlock(&slot_lock);

  return slot;
}

EMSCRIPTEN_KEEPALIVE void racket_em_free_table_slot(int slot) {
  pthread_mutex_lock(&slot_lock);
  free_slots[free_count++] = slot;
  pthread_mutex_unlock(&slot_lock);
}

#endif

int main(int argc, char **argv) {
  racket_boot_arguments_t ba;

  racket_em_console_init();

  memset(&ba, 0, sizeof(ba));

  ba.boot1_path = "/racket/lib/petite.boot";
  ba.boot2_path = "/racket/lib/scheme.boot";
  ba.boot3_path = "/racket/lib/racket.boot";

  ba.argc = argc - 1;
  ba.argv = argv + 1;

  ba.exec_file = "/racket/bin/racket";
  ba.run_file = "racket";
  ba.collects_dir = "/racket/collects\0"; /* extra NUL ends the path list */
  ba.config_dir = "/racket/etc";

  ba.exit_after = 1;

  racket_boot(&ba);

  return 0;
}
