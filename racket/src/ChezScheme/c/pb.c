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

#ifdef PBWASM
/* Support for chunks that are compiled to Wasm at run time (see
   "pbwasm.ss"): compile and instantiate a module that imports the
   executable's memory and function table, add each exported function
   `f<i>` to the table, and register the functions as chunks. */
# include <emscripten.h>

/* A `pb-chunk` instruction has a 16-bit chunk index */
# define PBWASM_MAX_CHUNKS 0x10000

/* A `pb-count` instruction at the start of a code object counts in
   its 24-bit payload; when the count reaches the threshold, the code
   object is reported to Scheme for translation, and the payload is
   set to `PBWASM_COUNT_DONE` */
# define PBWASM_HOT_THRESHOLD 0
# define PBWASM_COUNT_DONE 0xFFFFFF
/* Number of hot code objects that can be reported between events */
# define PBWASM_HOT_MAX 256

/* Initial value of `enable-pbwasm`: 0 = #f, 1 = always, 2 = demand */
# ifndef PBWASM_INITIAL_MODE
#  define PBWASM_INITIAL_MODE 0
# endif

/* Instantiates a module and puts its functions in the table: `slots`
   has one entry per function, either an existing table slot to reuse
   or -1 to grow the table, and the slot used is written back */
EM_JS(int, pbwasm_instantiate, (const void *bytes, int len, int count, int *slots), {
  try {
    var m = new WebAssembly.Module(HEAPU8.subarray(bytes, bytes + len));
    var inst = new WebAssembly.Instance(m, { e: { m: wasmMemory, t: wasmTable } });
    for (var i = 0; i < count; i++) {
      var slot = HEAP32[(slots >> 2) + i];
      var f = inst.exports["f" + i];
      if (slot < 0)
        HEAP32[(slots >> 2) + i] = wasmTable.grow(1, f);
      else
        wasmTable.set(slot, f);
    }
    return 0;
  } catch (e) {
    err("pbwasm: " + e);
    return -1;
  }
});

/* Clears a table slot, so that its module can be reclaimed once all
   of its functions are gone */
EM_JS(void, pbwasm_clear_slot, (int slot), {
  wasmTable.set(slot, null);
});

/* When enabled, new code objects are recorded (weakly) so that
   Scheme code can translate them later. */
static ptr pbwasm_pending;
static int pbwasm_recording;

/* Hot code objects reported by `pb-count`; since the interpreter
   cannot allocate, they're stored in a preallocated vector */
static ptr pbwasm_hot, pbwasm_hot_pending_id;
static int pbwasm_hot_count;

/* A copy of a code object that is made by `$instantiate-code-object`
   (for a foreign callable) has the original's `pb-chunk` instructions,
   so the original must be retained while a copy is reachable;
   otherwise, the original's chunk index could be released and reused.
   Each element of `pbwasm_copies` is an ephemeron pair that maps a
   copy to its original. */
static ptr pbwasm_copies;
static iptr pbwasm_copies_fuel;

static ptr S_pbwasm_take_pending(ptr record);
static ptr S_pbwasm_take_hot(void);
static ptr S_pbwasm_install(ptr bv, ptr out);
static ptr S_pbwasm_release(ptr index);
static ptr S_pbwasm_available(void);

/* Chunk indices that were used for run-time chunks and then released,
   kept as a stack; the table slot for a released index stays in
   `chunks` for reuse */
static int *pbwasm_free;
static int pbwasm_free_count;
/* Chunk indices below this one belong to chunks registered by other
   means, such as pbchunk boot files */
static int pbwasm_first_index = -1;
static int S_pbwasm_initial_mode(void);

void S_pbwasm_init(void) {
  S_protect(&pbwasm_pending);
  pbwasm_pending = Snil;
  S_protect(&pbwasm_copies);
  pbwasm_copies = Snil;
  S_protect(&pbwasm_hot);
  pbwasm_hot = S_vector(PBWASM_HOT_MAX);
  S_protect(&pbwasm_hot_pending_id);
  pbwasm_hot_pending_id = S_intern((const unsigned char *)"$pbwasm-hot-pending");
  Sforeign_symbol("(cs)pbwasm_install", (void *)S_pbwasm_install);
  Sforeign_symbol("(cs)pbwasm_take_pending", (void *)S_pbwasm_take_pending);
  Sforeign_symbol("(cs)pbwasm_take_hot", (void *)S_pbwasm_take_hot);
  Sforeign_symbol("(cs)pbwasm_release", (void *)S_pbwasm_release);
  Sforeign_symbol("(cs)pbwasm_available", (void *)S_pbwasm_available);
  Sforeign_symbol("(cs)pbwasm_initial_mode", (void *)S_pbwasm_initial_mode);
}

static int S_pbwasm_initial_mode(void) {
  return PBWASM_INITIAL_MODE;
}

/* Called by the interpreter, so it must not allocate. Returns 0 if
   there's no room to record `co`, in which case it will be reported
   again on a later call. */
static int pbwasm_note_hot(ptr tc, ptr co) {
  if (pbwasm_hot_count == PBWASM_HOT_MAX)
    return 0;
  SETVECTIT(pbwasm_hot, pbwasm_hot_count, co);
  pbwasm_hot_count++;
  S_set_symbol_value(pbwasm_hot_pending_id, Strue);
  SOMETHINGPENDING(tc) = Strue;
  return 1;
}

/* Returns a list of hot code objects reported since the last call. */
static ptr S_pbwasm_take_hot(void) {
  ptr l = Snil;
  while (pbwasm_hot_count > 0) {
    pbwasm_hot_count--;
    l = Scons(Svector_ref(pbwasm_hot, pbwasm_hot_count), l);
    SETVECTIT(pbwasm_hot, pbwasm_hot_count, Sfalse);
  }
  return l;
}

void S_pbwasm_note_code(ptr co) {
  if (pbwasm_recording)
    pbwasm_pending = S_weak_cons(co, pbwasm_pending);
}

void S_pbwasm_note_copy(ptr copy, ptr co) {
  /* An entry is needed only if `co` has been translated, but copies
     are rare enough to record them all */

  /* drop entries for unreachable copies, amortized over additions */
  if (pbwasm_copies_fuel <= 0) {
    ptr l = pbwasm_copies, prev = Snil;
    iptr count = 0;
    while (l != Snil) {
      if (Scar(Scar(l)) == Sbwp_object) {
        if (prev == Snil)
          pbwasm_copies = Scdr(l);
        else
          SETCDR(prev, Scdr(l));
      } else {
        prev = l;
        count++;
      }
      l = Scdr(l);
    }
    pbwasm_copies_fuel = count + 1;
  }
  pbwasm_copies_fuel--;

  pbwasm_copies = Scons(S_ephemeron_cons_in(0, copy, co), pbwasm_copies);
}

/* Returns the recorded code objects and starts or stops recording. */
static ptr S_pbwasm_take_pending(ptr record) {
  ptr l = pbwasm_pending;
  pbwasm_pending = Snil;
  pbwasm_recording = (record != Sfalse);
  return l;
}

/* Takes a bytevector containing a Wasm module and a bytevector with
   room for one 32-bit integer per exported chunk function. Fills the
   second bytevector with the chunk index of each function and returns
   0, or returns -1 on failure. */
static ptr S_pbwasm_install(ptr bv, ptr out) {
  int count = (int)(Sbytevector_length(out) / 4);
  int *indices = (int *)Sbytevector_data(out);
  int *slots, i, reused, fresh, start;

  if (pbwasm_first_index < 0)
    pbwasm_first_index = num_chunks;

  reused = (count < pbwasm_free_count) ? count : pbwasm_free_count;
  fresh = count - reused;
  start = num_chunks;
  if (start + fresh > PBWASM_MAX_CHUNKS)
    return Sfixnum(-1);

  /* choose indices: released ones first, then new ones */
  slots = malloc(sizeof(int) * count);
  for (i = 0; i < reused; i++) {
    indices[i] = pbwasm_free[pbwasm_free_count - 1 - i];
    slots[i] = (int)(uptr)chunks[indices[i]];
  }
  for (i = reused; i < count; i++) {
    indices[i] = start + (i - reused);
    slots[i] = -1;
  }

  if (pbwasm_instantiate(Sbytevector_data(bv), (int)Sbytevector_length(bv), count, slots) != 0) {
    free(slots);
    return Sfixnum(-1);
  }

  pbwasm_free_count -= reused;
  for (i = 0; i < reused; i++)
    chunks[indices[i]] = (chunk_t)(uptr)slots[i];
  if (fresh > 0)
    Sregister_pbchunks((void **)(slots + reused), start, start + fresh);

  free(slots);
  return Sfixnum(0);
}

/* Releases a chunk index whose code object is gone, so that it can be
   used again. */
static ptr S_pbwasm_release(ptr index) {
  int i = (int)Sfixnum_value(index);

  if ((pbwasm_first_index < 0) || (i < pbwasm_first_index) || (i >= num_chunks))
    return Sfalse;

  if (!pbwasm_free)
    pbwasm_free = malloc(sizeof(int) * PBWASM_MAX_CHUNKS);
  pbwasm_free[pbwasm_free_count++] = i;
  pbwasm_clear_slot((int)(uptr)chunks[i]);

  return Strue;
}

/* Returns the number of chunk indices that remain available. */
static ptr S_pbwasm_available(void) {
  return Sfixnum((num_chunks < PBWASM_MAX_CHUNKS ? PBWASM_MAX_CHUNKS - num_chunks : 0)
                 + pbwasm_free_count);
}
#endif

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
#ifdef pb_count /* not defined when bootstrapping from older "boot/pb" files */
    case pb_count:
# ifdef PBWASM
      {
        uptr n = (uptr)instr >> 8;
        if (n < PBWASM_HOT_THRESHOLD)
          *ip = instr + 0x100;
        else if (n != PBWASM_COUNT_DONE) {
          /* the instruction is at the start of the code object */
          if (pbwasm_note_hot(tc, (ptr)((uptr)TO_PTR(ip) - code_data_disp)))
            *ip = (instruction_t)((PBWASM_COUNT_DONE << 8) | pb_count);
        }
      }
# endif
      break;
#endif
    default:
      S_error_abort("illegal pb instruction");
      break;
    }
    ip = next_ip;
  }
}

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
