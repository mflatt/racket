;; wasm32-gen.ss
;; Included by "cpnanopass.ss" for the wasm32 machine type.
;;
;; The wasm32 back end uses the instruction selection and encoding of
;; "pb.ss", so that the compiler's usual treatment of labels, return
;; points, relocations, and rp headers applies unchanged. After all
;; code objects of a compilation unit are assembled, each code
;; object's instructions are compiled to the bodies of Wasm functions,
;; one for each piece of the code object (where most code objects
;; have a single piece). The code object's content is then replaced
;; by just the parts of the pb code that are needed at run time,
;; followed by the function bodies and a table of entry points:
;;
;;     <<rp header>? <dispatch word>>*  ; per entry point
;;     <literal word>*                  ; per distinct literal
;;     <Wasm function body>* <padding to 4 bytes>
;;     <extra types>    ; optional, for foreign calls and callables;
;;                      ; see `extra-types-area`
;;     <entry offset>*  ; n 32-bit offsets from the start of content,
;;                      ; grouped by piece
;;     <body offset> <body length> <piece's entry count>  ; per piece
;;     <extra-types offset or 0> <number of pieces> <n> <magic> <installed>
;;
;; The pb instructions are not included. Each entry point needs an
;; address within the code object, which is the address of its dispatch
;; word; an rp header is immediately before its return point's word, as
;; the rest of Chez Scheme expects; and literals are in the code object
;; so that the GC can relocate them. Until the content is replaced,
;; offsets refer to the pb code; `translate-code` maps them to offsets
;; in the pruned content when generating Wasm, and references among the
;; code objects of a compilation unit and return-point offsets for the
;; inspector are adjusted at the end.
;;
;; When a code object is created by `fasl-read` or by `compile`, the
;; kernel collects its function bodies into a module, instantiates the
;; module, adds the functions to the function table, and writes a
;; dispatch word at each entry point: the table index of the entry's
;; piece shifted left by 12 bits, combined with the entry's index
;; within the piece (so a piece has at most 4095 entries). A jump to
;; an address in
;; Scheme code reads the word at that address and tail-calls the
;; function with the address. A function computes its
;; code object's location from the address that it receives, so code
;; can be moved by the GC or copied without being retranslated.
;;
;; Each function has the type (machine-state, address, register ...)
;; -> i32, where the registers are `wasm32-param-regs`. At a transfer,
;; those registers are passed as arguments, and the thread context's
;; copies are stale; other registers are passed in the thread context.
;; A function with multiple entries gets the entry index by reading
;; the dispatch word again. A function returns 0 only to return to C (via the `pb-return`
;; instruction); otherwise, all transfers are tail calls. The type
;; section of every module starts the same way: type 0 is the function
;; type, and type 1+i is the type for pb call prototype i; the kernel
;; gets those types from "equates.h". A foreign call that does not
;; match a prototype uses a type that the code object lists among its
;; extra types; the kernel adds those to the module's type section and
;; patches the references in its copy of the function bodies.
;;
;; Entry points are the start of the code, return points (after an rp
;; header), and any address that is the target of a relocation from
;; code in the same compilation unit, such as a multiple-value return
;; point.

(define wasm32-finish-code!
  (let ()
    (define instr-bytes 4)
    (define ptr-bytes (constant ptr-bytes))
    (define entry-sub-bits 12)
    ;; maximum entries per piece (i.e., per function)
    (define slot-entries (fx- (fxsll 1 entry-sub-bits) 1))
    ;; a code object with more instructions is split into pieces
    (define max-piece-instrs 16384)
    ;; Node splitting to make a control-flow graph reducible copies at
    ;; most this many instructions per function; beyond that, branches
    ;; to the problematic nodes go through the function's dispatch
    (define max-split-instrs 1024)
    ;; Transfers to an entry can stay in the function only for a code
    ;; object with a single piece, and only for entries that are likely
    ;; to be reached that way, up to this many; registers that may be
    ;; live at those entries must be kept in locals at every exit that
    ;; might transfer locally
    (define max-local-entries 32)
    (define magic #x336D7377) ; "wsm3", changed when the trailer layout changes

    (define regs-offset 0)
    (define fpregs-offset (fx- (constant tc-pb-fpregs-disp) (constant tc-pb-regs-disp)))
    (define call-arena-offset (fx- (constant tc-pb-call-arena-disp) (constant tc-pb-regs-disp)))
    (define seen-offset (fx- (constant tc-wasm32-seen-disp) (constant tc-pb-regs-disp)))

    ;; ------------------------------------------------------------
    ;; Wasm encoding helpers

    (define (uleb o n)
      (let loop ([n n])
        (let ([b (bitwise-and n #x7F)] [n (bitwise-arithmetic-shift-right n 7)])
          (if (eqv? n 0)
              (put-u8 o b)
              (begin (put-u8 o (fxior b #x80)) (loop n))))))

    (define (sleb o n)
      (let loop ([n n])
        (let ([b (bitwise-and n #x7F)] [n (bitwise-arithmetic-shift-right n 7)])
          (if (or (and (eqv? n 0) (fx= 0 (fxand b #x40)))
                  (and (eqv? n -1) (not (fx= 0 (fxand b #x40)))))
              (put-u8 o b)
              (begin (put-u8 o (fxior b #x80)) (loop n))))))

    (define (s32 n) ; normalize to a signed 32-bit value
      (let ([n (bitwise-and n #xFFFFFFFF)])
        (if (>= n #x80000000) (- n #x100000000) n)))

    (define I32 #x7F)
    (define I64 #x7E)
    (define F64 #x7C)

    ;; ------------------------------------------------------------
    ;; Instruction decoding

    ;; An instruction is represented as a signed 32-bit integer
    (define (instr-op instr) (bitwise-and instr #xFF))
    (define (d-dest instr) (bitwise-and (bitwise-arithmetic-shift-right instr 8) #xF))
    (define (dr-reg instr) (bitwise-and (bitwise-arithmetic-shift-right instr 16) #xF))
    (define (di-imm instr) (bitwise-arithmetic-shift-right instr 16)) ; signed
    (define (di-imm/u instr) (bitwise-and (bitwise-arithmetic-shift-right instr 16) #xFFFF))
    (define (adr-imm instr) (bitwise-arithmetic-shift-right instr 12))
    (define (drr-reg1 instr) (bitwise-and (bitwise-arithmetic-shift-right instr 12) #xF))
    (define (drr-reg2 instr) (bitwise-and (bitwise-arithmetic-shift-right instr 16) #xF))
    (define (drr-imm instr) (bitwise-arithmetic-shift-right instr 16)) ; signed
    (define (i-imm instr) (bitwise-arithmetic-shift-right instr 8))

    (define n-regs (constant pb-reg-count))
    (define n-fpregs (constant pb-fpreg-count))

    ;; A table from opcode to a description: (kind . details)
    (define op-table (make-vector 256 #f))

    (define-syntax define-ops
      (syntax-rules ()
        [(_ [op kind detail ...] ...)
         (define op-table-initialized
           (begin
             (vector-set! op-table (constant op) (list 'kind 'detail ...))
             ...
             #t))]))

    (define-ops
      [pb-nop nop] ; with a nonzero payload, a live mark
      [pb-literal literal]
      [pb-mov16-pb-zero-bits-pb-shift0 mov16 #f 0]
      [pb-mov16-pb-zero-bits-pb-shift1 mov16 #f 1]
      [pb-mov16-pb-zero-bits-pb-shift2 mov16 #f 2]
      [pb-mov16-pb-zero-bits-pb-shift3 mov16 #f 3]
      [pb-mov16-pb-keep-bits-pb-shift0 mov16 #t 0]
      [pb-mov16-pb-keep-bits-pb-shift1 mov16 #t 1]
      [pb-mov16-pb-keep-bits-pb-shift2 mov16 #t 2]
      [pb-mov16-pb-keep-bits-pb-shift3 mov16 #t 3]
      [pb-mov-pb-i->i mov i->i]
      [pb-mov-pb-d->d mov d->d]
      [pb-mov-pb-i->d mov i->d]
      [pb-mov-pb-d->i mov d->i]
      [pb-mov-pb-s->d mov s->d]
      [pb-mov-pb-d->s mov d->s]
      [pb-mov-pb-d->s->d mov d->s->d]
      [pb-mov-pb-i-i-bits->d-bits mov i-i-bits->d-bits]
      [pb-mov-pb-d-lo-bits->i-bits mov d-lo-bits->i-bits]
      [pb-mov-pb-d-hi-bits->i-bits mov d-hi-bits->i-bits]
      [pb-bin-op-pb-no-signal-pb-add-pb-register binop #x6A reg]
      [pb-bin-op-pb-no-signal-pb-add-pb-immediate binop #x6A imm]
      [pb-bin-op-pb-no-signal-pb-sub-pb-register binop #x6B reg]
      [pb-bin-op-pb-no-signal-pb-sub-pb-immediate binop #x6B imm]
      [pb-bin-op-pb-no-signal-pb-mul-pb-register binop #x6C reg]
      [pb-bin-op-pb-no-signal-pb-mul-pb-immediate binop #x6C imm]
      [pb-bin-op-pb-no-signal-pb-div-pb-register binop #x6D reg]
      [pb-bin-op-pb-no-signal-pb-div-pb-immediate binop #x6D imm]
      [pb-bin-op-pb-no-signal-pb-and-pb-register binop #x71 reg]
      [pb-bin-op-pb-no-signal-pb-and-pb-immediate binop #x71 imm]
      [pb-bin-op-pb-no-signal-pb-ior-pb-register binop #x72 reg]
      [pb-bin-op-pb-no-signal-pb-ior-pb-immediate binop #x72 imm]
      [pb-bin-op-pb-no-signal-pb-xor-pb-register binop #x73 reg]
      [pb-bin-op-pb-no-signal-pb-xor-pb-immediate binop #x73 imm]
      [pb-bin-op-pb-no-signal-pb-lsl-pb-register binop #x74 reg]
      [pb-bin-op-pb-no-signal-pb-lsl-pb-immediate binop #x74 imm]
      [pb-bin-op-pb-no-signal-pb-lsr-pb-register binop #x76 reg]
      [pb-bin-op-pb-no-signal-pb-lsr-pb-immediate binop #x76 imm]
      [pb-bin-op-pb-no-signal-pb-asr-pb-register binop #x75 reg]
      [pb-bin-op-pb-no-signal-pb-asr-pb-immediate binop #x75 imm]
      [pb-bin-op-pb-no-signal-pb-lslo-pb-register binop #x74 reg]
      [pb-bin-op-pb-no-signal-pb-lslo-pb-immediate binop #x74 imm]
      [pb-bin-op-pb-signal-pb-add-pb-register sigop add reg]
      [pb-bin-op-pb-signal-pb-add-pb-immediate sigop add imm]
      [pb-bin-op-pb-signal-pb-sub-pb-register sigop sub reg]
      [pb-bin-op-pb-signal-pb-sub-pb-immediate sigop sub imm]
      [pb-bin-op-pb-signal-pb-mul-pb-register sigop mul reg]
      [pb-bin-op-pb-signal-pb-mul-pb-immediate sigop mul imm]
      [pb-bin-op-pb-signal-pb-subz-pb-register sigop subz reg]
      [pb-bin-op-pb-signal-pb-subz-pb-immediate sigop subz imm]
      [pb-bin-op-pb-signal-pb-subp-pb-register sigop subp reg]
      [pb-bin-op-pb-signal-pb-subp-pb-immediate sigop subp imm]
      [pb-cmp-op-pb-eq-pb-register cmp #x46 reg]
      [pb-cmp-op-pb-eq-pb-immediate cmp #x46 imm]
      [pb-cmp-op-pb-lt-pb-register cmp #x48 reg]
      [pb-cmp-op-pb-lt-pb-immediate cmp #x48 imm]
      [pb-cmp-op-pb-gt-pb-register cmp #x4A reg]
      [pb-cmp-op-pb-gt-pb-immediate cmp #x4A imm]
      [pb-cmp-op-pb-le-pb-register cmp #x4C reg]
      [pb-cmp-op-pb-le-pb-immediate cmp #x4C imm]
      [pb-cmp-op-pb-ge-pb-register cmp #x4E reg]
      [pb-cmp-op-pb-ge-pb-immediate cmp #x4E imm]
      [pb-cmp-op-pb-ab-pb-register cmp #x4B reg]
      [pb-cmp-op-pb-ab-pb-immediate cmp #x4B imm]
      [pb-cmp-op-pb-bl-pb-register cmp #x49 reg]
      [pb-cmp-op-pb-bl-pb-immediate cmp #x49 imm]
      [pb-cmp-op-pb-cs-pb-register cmp cs reg]
      [pb-cmp-op-pb-cs-pb-immediate cmp cs imm]
      [pb-cmp-op-pb-cc-pb-register cmp cc reg]
      [pb-cmp-op-pb-cc-pb-immediate cmp cc imm]
      [pb-fp-bin-op-pb-add-pb-register fpbinop #xA0]
      [pb-fp-bin-op-pb-sub-pb-register fpbinop #xA1]
      [pb-fp-bin-op-pb-mul-pb-register fpbinop #xA2]
      [pb-fp-bin-op-pb-div-pb-register fpbinop #xA3]
      [pb-un-op-pb-not-pb-register not reg]
      [pb-un-op-pb-not-pb-immediate not imm]
      [pb-fp-un-op-pb-sqrt-pb-register fpsqrt]
      [pb-fp-cmp-op-pb-eq-pb-register fpcmp #x61]
      [pb-fp-cmp-op-pb-lt-pb-register fpcmp #x63]
      [pb-fp-cmp-op-pb-le-pb-register fpcmp #x65]
      [pb-rev-op-pb-int16-pb-register rev int16]
      [pb-rev-op-pb-uint16-pb-register rev uint16]
      [pb-rev-op-pb-int32-pb-register rev uint32] ; same as uint32 for 32-bit registers
      [pb-rev-op-pb-uint32-pb-register rev uint32]
      [pb-rev-op-pb-int64-pb-register rev uint32] ; ditto
      [pb-ld-op-pb-int8-pb-register ld #x2C i reg]
      [pb-ld-op-pb-int8-pb-immediate ld #x2C i imm]
      [pb-ld-op-pb-uint8-pb-register ld #x2D i reg]
      [pb-ld-op-pb-uint8-pb-immediate ld #x2D i imm]
      [pb-ld-op-pb-int16-pb-register ld #x2E i reg]
      [pb-ld-op-pb-int16-pb-immediate ld #x2E i imm]
      [pb-ld-op-pb-uint16-pb-register ld #x2F i reg]
      [pb-ld-op-pb-uint16-pb-immediate ld #x2F i imm]
      [pb-ld-op-pb-int32-pb-register ld #x28 i reg]
      [pb-ld-op-pb-int32-pb-immediate ld #x28 i imm]
      [pb-ld-op-pb-uint32-pb-register ld #x28 i reg]
      [pb-ld-op-pb-uint32-pb-immediate ld #x28 i imm]
      [pb-ld-op-pb-int64-pb-register ld #x28 i reg]
      [pb-ld-op-pb-int64-pb-immediate ld #x28 i imm]
      [pb-ld-op-pb-double-pb-register ld #x2B d reg]
      [pb-ld-op-pb-double-pb-immediate ld #x2B d imm]
      [pb-ld-op-pb-single-pb-register ld #x2A s reg]
      [pb-ld-op-pb-single-pb-immediate ld #x2A s imm]
      [pb-st-op-pb-int8-pb-register st #x3A i reg]
      [pb-st-op-pb-int8-pb-immediate st #x3A i imm]
      [pb-st-op-pb-int16-pb-register st #x3B i reg]
      [pb-st-op-pb-int16-pb-immediate st #x3B i imm]
      [pb-st-op-pb-int32-pb-register st #x36 i reg]
      [pb-st-op-pb-int32-pb-immediate st #x36 i imm]
      [pb-st-op-pb-int64-pb-register st #x36 i reg]
      [pb-st-op-pb-int64-pb-immediate st #x36 i imm]
      [pb-st-op-pb-double-pb-register st #x39 d reg]
      [pb-st-op-pb-double-pb-immediate st #x39 d imm]
      [pb-st-op-pb-single-pb-register st #x38 s reg]
      [pb-st-op-pb-single-pb-immediate st #x38 s imm]
      [pb-b-op-pb-fals-pb-register b-reg fals]
      [pb-b-op-pb-fals-pb-immediate b-imm fals]
      [pb-b-op-pb-true-pb-register b-reg true]
      [pb-b-op-pb-true-pb-immediate b-imm true]
      [pb-b-op-pb-always-pb-register b-reg always]
      [pb-b-op-pb-always-pb-immediate b-imm always]
      [pb-b*-op-pb-register b* reg]
      [pb-b*-op-pb-immediate b* imm]
      [pb-adr adr]
      [pb-call call]
      [pb-return return]
      [pb-interp interp]
      [pb-stack-call stack-call]
      [pb-inc-pb-register inc reg]
      [pb-inc-pb-immediate inc imm]
      [pb-lock lock]
      [pb-cas cas]
      [pb-fence-pb-fence-store-store fence]
      [pb-fence-pb-fence-acquire fence]
      [pb-fence-pb-fence-release fence]
      [pb-call-arena-in arena in i]
      [pb-fp-call-arena-in arena in d]
      [pb-call-arena-out arena out i]
      [pb-fp-call-arena-out arena out d])

    (define (op-info instr)
      (or (vector-ref op-table (instr-op instr))
          (sorry! 'wasm32 "unsupported instruction ~x" (bitwise-and instr #xFFFFFFFF))))

    (define (sets-flag? instr)
      (memq (car (op-info instr)) '(sigop cmp fpcmp inc lock cas)))

    (define prototypes (constant pb-prototype-table))

    (define (prototype-for index)
      (or (ormap (lambda (p) (and (eqv? (cdr p) index) (car p))) prototypes)
          (sorry! 'wasm32 "unknown prototype ~s" index)))

    ;; type 0 is the function type; type 1+i is for prototype i
    (define (type-index proto)
      (fx+ 1 (cdr (or (assoc proto prototypes)
                      (sorry! 'wasm32 "unknown prototype ~s" proto)))))

    ;; Helper functions, as pointers in an array whose address is
    ;; imported as global 0; keep in sync with "pb.c"
    (define helper-interp 0)       ; S_pb_interp(tc, code)
    (define helper-ffi-call 1)     ; S_ffi_call(types, proc, arena)
    (define helper-resync 2)       ; with threads, for a slot beyond the thread's table
    (define helper-stack-get 3)    ; emscripten_stack_get_current()
    (define helper-stack-alloc 4)  ; _emscripten_stack_alloc(size)
    (define helper-stack-restore 5) ; _emscripten_stack_restore(sp)
    (define helper-deactivate 6)   ; deactivates the current thread
    (define helper-activate 7)     ; reactivates the current thread
    (define helper-save-errno 8)   ; saves `errno` in the thread context
    (define helper-callable-activate 9)   ; activates the thread for a callable, returning a state
    (define helper-callable-arena 10)     ; returns the current thread's call arena
    (define helper-callable-invoke 11)    ; runs a callable's code, given its vector
    (define helper-callable-deactivate 12) ; restores the state from `helper-callable-activate`
    (define helper-callable-sync 13)      ; with threads, adds other threads' callables to this thread's table
    (define helper-callable-version 14)   ; with threads, not a function: the version of the callables

    ;; ------------------------------------------------------------
    ;; Foreign calls

    ;; A foreign call that does not match a prototype is described by
    ;; a vector, as for "ffi.c":
    ;;   #(cached abi fixed-arg-count adjust-active? save-errno result-type
    ;;     result-as-arg? arg-type ...)
    ;; where a type is an `ffi-typerep` fixnum, a boxed `ffi-typerep` for
    ;; a non-compound `&` type, a vector of field types for a struct, a
    ;; list of alternatives for a union, or `(type . length)` for an
    ;; array. Arguments and results are in the call arena as laid out
    ;; by `do-types/arena` in "pb.ss". The call follows the WebAssembly
    ;; C ABI used by Clang and Emscripten: a struct or union with a
    ;; single scalar element is passed and returned as that element; an
    ;; empty struct is ignored; any other struct or union is passed as a
    ;; pointer to a copy and returned through a pointer that is passed
    ;; as an extra first argument; and variable arguments are passed as
    ;; a pointer to a buffer where each argument is aligned to its size.

    (define F32 #x7D)

    (define (typerep=? t name) (and (fixnum? t) (fx= t name)))

    (define (scalar-layout t) ; size, which is also alignment
      (cond
        [(or (typerep=? t (constant ffi-typerep-uint8)) (typerep=? t (constant ffi-typerep-sint8))) 1]
        [(or (typerep=? t (constant ffi-typerep-uint16)) (typerep=? t (constant ffi-typerep-sint16))) 2]
        [(or (typerep=? t (constant ffi-typerep-uint64)) (typerep=? t (constant ffi-typerep-sint64))
             (typerep=? t (constant ffi-typerep-double)))
         8]
        [else 4]))

    (define (array-type? t) (and (pair? t) (fixnum? (cdr t))))

    (define (round-up n align) (fx* align (fxquotient (fx+ n (fx- align 1)) align)))

    ;; returns (size . alignment) for a compound type
    (define (compound-layout t)
      (cond
        [(fixnum? t) (let ([n (scalar-layout t)]) (cons n n))]
        [(vector? t)
         (let loop ([i 0] [size 0] [align 1])
           (if (fx= i (vector-length t))
               (cons (round-up size align) align)
               (let* ([l (compound-layout (vector-ref t i))]
                      [a (cdr l)])
                 (loop (fx+ i 1) (fx+ (round-up size a) (car l)) (fxmax align a)))))]
        [(array-type? t)
         (let ([l (compound-layout (car t))])
           (cons (fx* (car l) (cdr t)) (cdr l)))]
        [else ; union
         (let loop ([t t] [size 0] [align 1])
           (if (null? t)
               (cons (round-up size align) align)
               (let ([l (compound-layout (car t))])
                 (loop (cdr t) (fxmax size (car l)) (fxmax align (cdr l))))))]))

    ;; returns the scalar type of a compound type with a single scalar
    ;; element, ignoring empty elements, or #f
    (define (single-element t)
      (define (elements t) ; non-empty elements
        (cond
          [(vector? t) (filter (lambda (t) (fx> (car (compound-layout t)) 0)) (vector->list t))]
          [(array-type? t) (if (fx= (car (compound-layout t)) 0) '() (make-list (cdr t) (car t)))]
          [else (filter (lambda (t) (fx> (car (compound-layout t)) 0)) t)]))
      (let ([e (let loop ([t t])
                 (cond
                   [(fixnum? t) t]
                   [else (let ([l (elements t)])
                           (and (pair? l) (null? (cdr l)) (loop (car l))))]))])
        (and e
             (fx= (scalar-layout e) (car (compound-layout t)))
             e)))

    (define (wasm-type t) ; for a scalar type
      (cond
        [(or (typerep=? t (constant ffi-typerep-uint64)) (typerep=? t (constant ffi-typerep-sint64))) I64]
        [(typerep=? t (constant ffi-typerep-float)) F32]
        [(typerep=? t (constant ffi-typerep-double)) F64]
        [else I32]))

    ;; Classifies an argument or result type as one of
    ;;   (scalar t)  ; scalar value in the arena
    ;;   (ref t box?) ; pointer in the arena to a value of scalar type t,
    ;;                ; where `box?` means a non-compound `&` type
    ;;   (copy size) ; pointer in the arena to a compound value to copy
    ;;   (skip)      ; empty compound value
    (define (classify t)
      (cond
        [(fixnum? t) (list 'scalar t)]
        [(box? t) (list 'ref (unbox t) #t)]
        [else
         (let ([size (car (compound-layout t))])
           (cond
             [(fx= size 0) (list 'skip)]
             [(single-element t) => (lambda (e) (list 'ref e #f))]
             [else (list 'copy size)]))]))

    (define (arena-wide? t) ; takes 8 bytes, 8-byte aligned, in the arena
      (or (typerep=? t (constant ffi-typerep-uint64)) (typerep=? t (constant ffi-typerep-sint64))
          (typerep=? t (constant ffi-typerep-double)) (typerep=? t (constant ffi-typerep-float))))

    ;; Computes the C signature and arena layout of a foreign call or
    ;; callable with type description `types`, where `base` is the
    ;; offset of the arena; an argument is (class arena-offset variadic? type),
    ;; and a variable argument in the buffer is (arg offset type promote-float?)
    (define (ffi-signature types base)
      (let* ([n-fixed (vector-ref types 2)]
             [adjust-active? (vector-ref types 3)]
             [save-errno? (vector-ref types 4)]
             [res (classify (vector-ref types 5))]
             [result-as-arg? (vector-ref types 6)]
             [arg-types (list-tail (vector->list types) 7)]
             ;; (class arena-offset variadic? type) for each argument
             [args (let loop ([ts arg-types] [i 0] [off (if result-as-arg? ptr-bytes 0)])
                     (if (null? ts)
                         '()
                         (let* ([t (car ts)]
                                [off (if (arena-wide? t) (round-up off 8) off)])
                           (cons (list (classify t) (fx+ base off)
                                       (and (fx> n-fixed 0) (fx>= i n-fixed))
                                       t)
                                 (loop (cdr ts) (fx+ i 1) (fx+ off (if (arena-wide? t) 8 ptr-bytes)))))))]
             [fixed (filter (lambda (a) (not (caddr a))) args)]
             [variadic (filter caddr args)]
             [varargs? (fx> n-fixed 0)]
             [sret? (eq? (car res) 'copy)]
             [res-scalar (case (car res)
                           [(scalar ref) (and (not (typerep=? (cadr res) (constant ffi-typerep-void)))
                                              (cadr res))]
                           [else #f])]
             ;; variadic arguments in the buffer: (arg offset type promote-float?)
             [va-layout (let loop ([as variadic] [off 0])
                          (if (null? as)
                              (list off)
                              (let* ([a (car as)] [c (car a)])
                                (case (car c)
                                  [(skip) (loop (cdr as) off)]
                                  [(copy)
                                   (let ([off (round-up off 4)])
                                     (cons (list a off (constant ffi-typerep-pointer) #f)
                                           (loop (cdr as) (fx+ off 4))))]
                                  [else
                                   (let* ([t (cadr c)]
                                          [promote? (or (eq? (car c) 'scalar) (caddr c))]
                                          [t (if (and promote? (typerep=? t (constant ffi-typerep-float)))
                                                 (constant ffi-typerep-double)
                                                 t)]
                                          [size (fxmax 4 (scalar-layout t))]
                                          [off (round-up off size)])
                                     (cons (list a off t promote?)
                                           (loop (cdr as) (fx+ off size))))]))))]
             [va-size (car (last-pair va-layout))]
             [va-items (list-head va-layout (fx- (length va-layout) 1))]
             [params (append (if sret? (list I32) '())
                             (fold-right (lambda (a ps)
                                           (case (car (car a))
                                             [(skip) ps]
                                             [(copy) (cons I32 ps)]
                                             [else (cons (wasm-type (cadr (car a))) ps)]))
                                         '()
                                         fixed)
                             (if varargs? (list I32) '()))]
             [results (if res-scalar (list (wasm-type res-scalar)) '())])
        (values n-fixed adjust-active? save-errno? res result-as-arg? args fixed variadic
                varargs? sret? res-scalar va-size va-items params results)))

    ;; ------------------------------------------------------------
    ;; Foreign callables

    ;; A callable's code object includes a "stub": a function with the
    ;; callable's C type, which the kernel instantiates for each
    ;; callable made from the code object, importing the callable's
    ;; immobile vector (see `S_ffi_closure` in "pb.c") as global 1. The
    ;; stub moves its arguments to the call arena as laid out by
    ;; `do-types/arena` in "pb.ss", runs the callable's code (which
    ;; reads the arguments from the arena and leaves its result there),
    ;; and returns the result. Returns the stub's type and body as
    ;; byte lists.
    (define (callable-stub types)
      (let*-values ([(n-fixed adjust-active? save-errno? res result-as-arg? args fixed variadic
                              varargs? sret? res-scalar va-size va-items params results)
                     (ffi-signature types 0)])
        (let*-values ([(o get-bytes) (open-bytevector-output-port)]
                      [(n-params) (length params)]
                      [(L-sp) n-params]
                      [(L-state) (fx+ n-params 1)]
                      [(L-arena) (fx+ n-params 2)]
                      [(L-ret) (fx+ n-params 3)]
                      [(L-tmp) (fx+ n-params 4)]
                      [(va-param) (fx- n-params 1)]
                      ;; argument -> parameter index, for fixed arguments
                      [(param-of) (let loop ([as fixed] [i (if sret? 1 0)] [acc '()])
                                    (cond
                                      [(null? as) acc]
                                      [(eq? (car (car (car as))) 'skip) (loop (cdr as) i acc)]
                                      [else (loop (cdr as) (fx+ i 1) (cons (cons (car as) i) acc))]))]
                      [(result-size) (let ([t (vector-ref types 5)])
                                       (car (compound-layout (if (box? t) (unbox t) t))))]
                      [(use-stack?) (or (and result-as-arg? (not sret?))
                                        (ormap (lambda (a) (memq (car (car a)) '(ref skip))) args))])
          (define (op b) (put-u8 o b))
          (define (get l) (op #x20) (uleb o l))
          (define (set l) (op #x21) (uleb o l))
          (define (i32 n) (op #x41) (sleb o (s32 n)))
          (define (mem opcode offset) (op opcode) (uleb o 0) (uleb o offset))
          (define (call-helper proto helper)
            (op #x23) (uleb o 0) ; global.get helpers
            (mem #x28 (fx* helper 4))
            (op #x11) (uleb o (type-index proto)) (uleb o 0))
          (define (alloc size) ; leaves the address on the stack
            (i32 (round-up (fxmax size 8) 8))
            (call-helper '(uptr uptr) helper-stack-alloc))
          (define (load-scalar t offset) ; address on stack
            (cond
              [(typerep=? t (constant ffi-typerep-sint8)) (mem #x2C offset)]
              [(typerep=? t (constant ffi-typerep-uint8)) (mem #x2D offset)]
              [(typerep=? t (constant ffi-typerep-sint16)) (mem #x2E offset)]
              [(typerep=? t (constant ffi-typerep-uint16)) (mem #x2F offset)]
              [(eqv? (wasm-type t) I64) (mem #x29 offset)]
              [(eqv? (wasm-type t) F32) (mem #x2A offset)]
              [(eqv? (wasm-type t) F64) (mem #x2B offset)]
              [else (mem #x28 offset)]))
          (define (store-scalar t offset) ; address and value on stack
            (case (scalar-layout t)
              [(1) (mem #x3A offset)]
              [(2) (mem #x3B offset)]
              [else
               (cond
                 [(eqv? (wasm-type t) I64) (mem #x37 offset)]
                 [(eqv? (wasm-type t) F32) (mem #x38 offset)]
                 [(eqv? (wasm-type t) F64) (mem #x39 offset)]
                 [else (mem #x36 offset)])]))
          ;; pushes the C value of argument `a` with type `t`, returning
          ;; #t if it's a float promoted to a double
          (define (push-arg a t)
            (cond
              [(caddr a)
               (let ([item (or (assq a va-items) (sorry! 'wasm32 "missing variable argument"))])
                 (get va-param)
                 (let ([bt (caddr item)])
                   (load-scalar (if (fx< (scalar-layout bt) 4) (constant ffi-typerep-uint32) bt) (cadr item))
                   (and (cadddr item) (typerep=? t (constant ffi-typerep-float)))))]
              [else
               (get (cdr (or (assq a param-of) (sorry! 'wasm32 "missing argument"))))
               #f]))
          (uleb o 1) (uleb o 5) (op I32) ; locals
          (when adjust-active?
            (call-helper '(uptr) helper-callable-activate)
            (set L-state))
          (call-helper '(uptr) helper-callable-arena)
          (set L-arena)
          (when use-stack?
            (call-helper '(uptr) helper-stack-get)
            (set L-sp))
          ;; a pointer for the result
          (when result-as-arg?
            (get L-arena)
            (cond
              [sret? (get 0)]
              [else (alloc result-size) (op #x22) (uleb o L-ret)]) ; local.tee
            (mem #x36 0))
          (for-each
           (lambda (a)
             (let ([c (car a)] [off (cadr a)])
               (case (car c)
                 [(skip) (get L-arena) (get L-sp) (mem #x36 off)]
                 [(copy) (get L-arena) (push-arg a (constant ffi-typerep-pointer)) (mem #x36 off)]
                 [(ref)
                  ;; spill the value to the stack, and pass its address
                  (let ([t (cadr c)])
                    (alloc (car (compound-layout (let ([t (cadddr a)]) (if (box? t) (unbox t) t)))))
                    (set L-tmp)
                    (get L-tmp)
                    (when (push-arg a t) (op #xB6)) ; f32.demote_f64
                    (store-scalar t 0)
                    (get L-arena) (get L-tmp) (mem #x36 off))]
                 [else ; scalar
                  (let ([t (cadr c)])
                    (get L-arena)
                    (let ([promoted? (push-arg a t)])
                      (cond
                        [(typerep=? t (constant ffi-typerep-float))
                         (unless promoted? (op #xBB)) ; f64.promote_f32
                         (mem #x39 off)]
                        [(eqv? (wasm-type t) I64) (mem #x37 off)]
                        [(eqv? (wasm-type t) F64) (mem #x39 off)]
                        [else
                         (cond
                           [(typerep=? t (constant ffi-typerep-sint8)) (op #xC0)]
                           [(typerep=? t (constant ffi-typerep-uint8)) (i32 #xFF) (op #x71)]
                           [(typerep=? t (constant ffi-typerep-sint16)) (op #xC1)]
                           [(typerep=? t (constant ffi-typerep-uint16)) (i32 #xFFFF) (op #x71)])
                         (mem #x36 off)])))])))
           args)
          (op #x23) (uleb o 1) ; global.get vector
          (call-helper '(void uptr) helper-callable-invoke)
          ;; push the result, which stays on the stack through the
          ;; remaining calls
          (when res-scalar
            (cond
              [result-as-arg? (get L-ret) (load-scalar res-scalar 0)]
              [else
               (get L-arena)
               (cond
                 [(typerep=? res-scalar (constant ffi-typerep-float)) (mem #x2B 0) (op #xB6)]
                 [(eqv? (wasm-type res-scalar) I64) (mem #x29 0)]
                 [(eqv? (wasm-type res-scalar) F64) (mem #x2B 0)]
                 [else (mem #x28 0)])]))
          (when use-stack?
            (get L-sp)
            (call-helper '(void uptr) helper-stack-restore))
          (when adjust-active?
            (get L-state)
            (call-helper '(void uptr) helper-callable-deactivate))
          (op #x0B)
          (values (append (list #x60 (length params)) params (list (length results)) results)
                  (bytevector->u8-list (get-bytes))))))

    ;; Finds the type description of a callable, which "pb.ss" loads
    ;; into %Carg7 (register 15) for `asm-foreign-callable`, or
    ;; returns #f; a callable's code has the template flag
    (define (callable-types c items lit-target)
      (and
       (fxlogtest (code-record-flags c) (constant code-flag-template))
       (let loop ([k 0])
        (and (fx< k (vector-length items))
             (let* ([item (vector-ref items k)] [instr (cdr item)])
               (or (and (fx= (instr-op instr) (constant pb-literal))
                        (fx= (d-dest instr) 15)
                        (let ([t (lit-target (fx+ (car item) instr-bytes))])
                          (and t
                               (pair? (cadr t))
                               (eq? (car (cadr t)) 'object)
                               (let ([v (cadr (cadr t))])
                                 (and (vector? v) (fx>= (vector-length v) 7) v)))))
                   (loop (fx+ k 1))))))))

    ;; Extra function types for the code object being translated, as a
    ;; reversed list of encoded types, and the places in its function
    ;; bodies that refer to them, as (piece body-offset . index); see
    ;; `extra-types-area`
    ;; These are per thread, since threads can compile concurrently
    (define-syntax define-thread-local
      (syntax-rules ()
        [(_ id init)
         (begin
           (define param (if-feature pthreads
                                     (make-thread-parameter init)
                                     (make-parameter init)))
           (define-syntax id
             (identifier-syntax
              [_ (param)]
              [(set! _ e) (param e)])))]))
    (define-thread-local extra-types '())
    (define-thread-local extra-sites '())
    (define-thread-local current-piece 0)

    ;; Direct calls in the code object being translated, for transfers
    ;; to other code objects in the same compilation unit, as (piece
    ;; body-offset . literal-offset): the kernel uses the address in the
    ;; literal word to find the target's function in the same module,
    ;; and it patches the 5-byte LEB128 function index in the body
    (define-thread-local direct-calls '())
    (define (extra-type-index bytes)
      (let loop ([l extra-types] [i (fx- (length extra-types) 1)])
        (cond
          [(null? l) (set! extra-types (cons bytes extra-types)) (length (cdr extra-types))]
          [(equal? (car l) bytes) i]
          [else (loop (cdr l) (fx- i 1))])))

    ;; With threads, memory is shared, so `inc`, `lock`, and `cas` use
    ;; atomic instructions, and compiled code is in table 1 (and C
    ;; functions are in table 0); see "pb.c"
    (define threaded? (if-feature pthreads #t #f))
    (define code-table (if threaded? 1 0))

    ;; ------------------------------------------------------------
    ;; Code image

    ;; Returns the content of a code object as a bytevector, a list of
    ;; offsets of the `code-top-link` word of each rp header, and a list
    ;; of relocations as (code-offset item-offset item)
    (define (code-image size code-list)
      (let ([bv (make-bytevector size 0)])
        (let loop ([c* code-list] [a 0] [toplinks '()] [relocs '()])
          (cond
            [(null? c*)
             (unless (fx= a size) (sorry! 'wasm32 "code size mismatch ~s ~s" a size))
             (values bv (reverse toplinks) relocs)]
            [else
             (let ([c (car c*)])
               (record-case c
                 [(byte) n (bytevector-u8-set! bv a (bitwise-and n #xFF)) (loop (cdr c*) (fx+ a 1) toplinks relocs)]
                 [(word) n (bytevector-u16-set! bv a (bitwise-and n #xFFFF) (endianness little)) (loop (cdr c*) (fx+ a 2) toplinks relocs)]
                 [(long) n (bytevector-u32-set! bv a (bitwise-and n #xFFFFFFFF) (endianness little)) (loop (cdr c*) (fx+ a 4) toplinks relocs)]
                 [(quad) n (bytevector-u64-set! bv a (bitwise-and n #xFFFFFFFFFFFFFFFF) (endianness little)) (loop (cdr c*) (fx+ a 8) toplinks relocs)]
                 [(code-top-link) () (loop (cdr c*) (fx+ a ptr-bytes) (cons a toplinks) relocs)]
                 [(abs) (n x) (loop (cdr c*) (fx+ a ptr-bytes) toplinks (cons (list a n x) relocs))]
                 ;; the marker follows the literal word, and for `pb-proc`, also
                 ;; the `b` or `call` instruction after the word
                 [(pb-abs) (n x) (loop (cdr c*) a toplinks (cons (list (fx- a ptr-bytes) n x) relocs))]
                 [(pb-proc) (n x) (loop (cdr c*) a toplinks (cons (list (fx- a ptr-bytes instr-bytes) n x) relocs))]
                 [else (sorry! 'wasm32 "unexpected code item ~s" c)]))]))))

    (define (code-u32 bv i) (bytevector-s32-ref bv i (endianness little)))

    ;; Returns a vector of items, where each item is an offset with an
    ;; instruction; skips literal words and rp headers
    (define (decode bv size toplinks)
      (let ([headers ; sorted list of (start . end)
             (map (lambda (p)
                    (if (fx= 1 (fxand 1 (bytevector-u8-ref bv (fx+ p ptr-bytes))))
                        (cons p (fx+ p (fx* 2 ptr-bytes)))                     ; compact
                        (cons (fx- p (fx* 2 ptr-bytes)) (fx+ p (fx* 2 ptr-bytes)))))
                  toplinks)])
        (let loop ([i 0] [headers headers] [items '()])
          (cond
            [(fx>= i size) (list->vector (reverse items))]
            [(and (pair? headers) (fx= i (caar headers)))
             (loop (cdar headers) (cdr headers) items)]
            [else
             (let ([instr (code-u32 bv i)])
               (loop (if (fx= (instr-op instr) (constant pb-literal))
                         (fx+ i instr-bytes ptr-bytes)
                         (fx+ i instr-bytes))
                     headers
                     (cons (cons i instr) items)))]))))

    ;; ------------------------------------------------------------
    ;; Translating one code object

    (define L-ms 0)
    (define L-ip 1)
    (define param-regs (constant wasm32-param-regs)) ; parameters start at 2
    (define L-sub (fx+ 2 (length param-regs)))
    (define L-flag (fx+ L-sub 1))
    (define L-base (fx+ L-sub 2))
    (define L-pc (fx+ L-sub 3))
    (define L-ret (fx+ L-sub 4))
    (define L-t0 (fx+ L-sub 5))
    (define L-t1 (fx+ L-sub 6))
    (define L-t2 (fx+ L-sub 7))
    (define L-t3 (fx+ L-sub 8))
    (define L-r0 (fx+ L-sub 9))  ; other i32 registers
    (define L-i64 (fx+ L-r0 (fx- n-regs (length param-regs))))
    (define reg-locals ; register -> local
      (let ([vec (make-vector n-regs #f)])
        (do ([l param-regs (cdr l)] [i 2 (fx+ i 1)]) ((null? l)) (vector-set! vec (car l) i))
        (let loop ([k 0] [i L-r0])
          (cond
            [(fx= k n-regs) vec]
            [(vector-ref vec k) (loop (fx+ k 1) i)]
            [else (vector-set! vec k i) (loop (fx+ k 1) (fx+ i 1))]))))
    (define L-f0 (fx+ L-i64 1))  ; f64 registers
    (define L-ftmp (fx+ L-f0 n-fpregs))
    (define (R k) (vector-ref reg-locals k))
    (define (bit k) (bitwise-arithmetic-shift-left 1 k))
    (define param-mask (fold-left (lambda (m k) (bitwise-ior m (bit k))) 0 param-regs))
    (define (F k) (fx+ L-f0 k))

    ;; Translates the decoded items of a code object, given its entry
    ;; offsets. A large code object is split into pieces, each with its
    ;; own Wasm function, to keep functions small enough for a Wasm
    ;; engine to optimize. Returns a list of pieces, where each piece is
    ;; (entries . body), and `entries` are the piece's entry offsets in
    ;; sub-index order.
    ;; `lit-target` maps the offset of a literal word to the item that
    ;; the word refers to, if any, as (n x) from a relocation
    ;; `named-self-ref?` indicates that the code refers to a variable
    ;; with the same name as the code
    ;; Also returns a procedure that maps an offset in the pb code to an
    ;; offset in the pruned content, and the pruned content as a code list
    (define (translate-code items entries code lit-target named-self-ref? headers)
      (define n (vector-length items))
      (define (item-off k) (car (vector-ref items k)))
      (define (item-instr k) (cdr (vector-ref items k)))
      (define (item-end k)
        (fx+ (item-off k) (if (fx= (instr-op (item-instr k)) (constant pb-literal))
                              (fx+ instr-bytes ptr-bytes)
                              instr-bytes)))
      (define (cond-branch? instr)
        (let ([info (op-info instr)])
          (and (eq? (car info) 'b-imm) (not (eq? (cadr info) 'always)))))
      (define (branch-target k) (fx+ (item-off k) instr-bytes (i-imm (item-instr k))))
      ;; For a `b` through a register that is loaded by an immediately
      ;; preceding `literal`, as for a jump to a known procedure or
      ;; library entry: returns the entry offset if the target is in
      ;; this code object, `other` if the target is elsewhere, or #f if
      ;; the target is unknown
      (define (known-jump-target k)
        (and (fx> k 0)
             (let ([prev (item-instr (fx- k 1))])
               (and (fx= (instr-op prev) (constant pb-literal))
                    (fx= (item-end (fx- k 1)) (item-off k))
                    (fx= (d-dest prev) (dr-reg (item-instr k)))
                    (let ([r (lit-target (fx+ (item-off (fx- k 1)) instr-bytes))])
                      (and r
                           (if (eq? (cadr r) code)
                               (fx- (car r) (constant code-data-disp))
                               'other)))))))
      ;; For a `b-reg` at item k, the offset of the literal word that
      ;; supplies the target, if the target is in another code object of
      ;; the same compilation unit
      (define (direct-jump-literal k)
        (and (eq? (known-jump-target k) 'other)
             (let* ([off (fx+ (item-off (fx- k 1)) instr-bytes)] [x (cadr (lit-target off))])
               (and (pair? x) (eq? (car x) 'code) off))))
      ;; For a `stack-call` at item k whose type description is in
      ;; register r, finds the description as loaded by a recent
      ;; `literal` instruction, or returns #f
      (define (stack-call-types k r)
        (let loop ([j (fx- k 1)] [limit 8])
          (and (fx>= j 0)
               (fx> limit 0)
               (let* ([instr (item-instr j)] [kind (car (op-info instr))])
                 (cond
                   [(fx= (instr-op instr) (constant pb-literal))
                    (and (fx= (d-dest instr) r)
                         (let ([t (lit-target (fx+ (item-off j) instr-bytes))])
                           (and t
                                (pair? (cadr t))
                                (eq? (car (cadr t)) 'object)
                                (let ([v (cadr (cadr t))])
                                  (and (vector? v) (fx>= (vector-length v) 7) v)))))]
                   [(memq kind '(b-imm b-reg call stack-call interp return)) #f]
                   [else (loop (fx- j 1) (fx- limit 1))])))))
      ;; offset -> item index
      (define off->k
        (let ([ht (make-eqv-hashtable)])
          (do ([k 0 (fx+ k 1)]) ((fx= k n) ht) (hashtable-set! ht (item-off k) k))))
      (define (check-entry off)
        (let ([k (hashtable-ref off->k off #f)])
          (unless k (sorry! 'wasm32 "entry ~s is not an instruction" off))
          (when (and (fx> k 0)
                     (fx= (item-end (fx- k 1)) off)
                     (sets-flag? (item-instr (fx- k 1))))
            (sorry! 'wasm32 "entry ~s follows a flag-setting instruction" off))))
      ;; block leaders: entries, targets of immediate branches, and
      ;; instructions after conditional branches
      (define leaders
        (let ([ht (make-eqv-hashtable)])
          (for-each (lambda (off) (hashtable-set! ht off #t)) entries)
          (do ([k 0 (fx+ k 1)]) ((fx= k n))
            (let* ([instr (item-instr k)] [info (op-info instr)])
              (when (eq? (car info) 'b-imm)
                (let ([target (branch-target k)])
                  (unless (hashtable-ref off->k target #f)
                    (sorry! 'wasm32 "branch target ~s is not an instruction" target))
                  (hashtable-set! ht target #t))
                (when (and (cond-branch? instr)
                           (fx< (fx+ k 1) n)
                           (fx= (item-off (fx+ k 1)) (item-end k)))
                  (hashtable-set! ht (item-end k) #t)))))
          (let ([v (hashtable-keys ht)])
            (vector-sort! fx< v)
            v)))
      (define n-leaders (vector-length leaders))
      ;; A piece can start at a leader that is not reached by falling
      ;; through from a flag-setting instruction, since the flag is a local
      (define (boundary-ok? off)
        (let ([k (hashtable-ref off->k off #f)])
          (or (fx= k 0)
              (not (fx= (item-end (fx- k 1)) off))
              (not (sets-flag? (item-instr (fx- k 1)))))))
      ;; piece start offsets; every leader is a possible entry, so
      ;; limiting the leaders in a piece limits its entries
      (define starts
        (let loop ([j 0] [count 0] [m 0] [acc '()])
          (cond
            [(fx= j n-leaders) (list->vector (reverse acc))]
            [else
             (let* ([off (vector-ref leaders j)]
                    [k (hashtable-ref off->k off #f)]
                    [k-next (if (fx< (fx+ j 1) n-leaders)
                                (hashtable-ref off->k (vector-ref leaders (fx+ j 1)) #f)
                                n)]
                    [size (fx- k-next k)])
               (if (or (null? acc)
                       (and (or (fx> (fx+ count size) max-piece-instrs)
                                (fx>= m slot-entries))
                            (boundary-ok? off)))
                   (loop (fx+ j 1) size 1 (cons off acc))
                   (loop (fx+ j 1) (fx+ count size) (fx+ m 1) acc)))])))
      (define n-pieces (vector-length starts))
      (define (piece-of off) ; index of the piece containing `off`, or -1
        (let loop ([lo 0] [hi n-pieces])
          (if (fx= lo hi)
              (fx- lo 1)
              (let ([mid (fxsrl (fx+ lo hi) 1)])
                (if (fx<= (vector-ref starts mid) off)
                    (loop (fx+ mid 1) hi)
                    (loop lo mid))))))
      (define (piece-end p) (and (fx< (fx+ p 1) n-pieces) (vector-ref starts (fx+ p 1))))
      ;; entries of each piece: the code object's entries, the start of
      ;; each piece after the first, and targets of branches from other pieces
      (define piece-entries
        (let ([v (make-vector n-pieces '())])
          (define (add! off)
            (let ([p (piece-of off)])
              (vector-set! v p (cons off (vector-ref v p)))))
          (for-each add! entries)
          (do ([p 1 (fx+ p 1)]) ((fx>= p n-pieces)) (add! (vector-ref starts p)))
          (when (fx> n-pieces 1)
            (do ([k 0 (fx+ k 1)]) ((fx= k n))
              (when (eq? (car (op-info (item-instr k))) 'b-imm)
                (let ([p (piece-of (item-off k))] [target (branch-target k)])
                  (unless (or (fx< p 0) (fx= p (piece-of target)))
                    (add! target))))))
          (vector-map (lambda (l)
                        (let loop ([l (list-sort fx< l)])
                          (cond
                            [(null? l) '()]
                            [(and (pair? (cdr l)) (fx= (car l) (cadr l))) (loop (cdr l))]
                            [else (cons (car l) (loop (cdr l)))])))
                      v)))
      (define _check-entries
        (vector-for-each (lambda (es)
                           (for-each check-entry es)
                           (when (fx> (length es) slot-entries)
                             (sorry! 'wasm32 "too many entry points in a piece: ~s" (length es))))
                         piece-entries))

      ;; The pruned content: a dispatch word for each entry, preceded by
      ;; an rp header if the entry is a return point, and then a word for
      ;; each distinct literal
      (define new-offs (make-eqv-hashtable)) ; entry or literal offset -> new offset
      (define (new-off off)
        (or (hashtable-ref new-offs off #f)
            (sorry! 'wasm32 "no new offset for ~s" off)))
      (define new-size 0)
      (define new-code-list
        (let ([acc '()] [a 0])
          (define (add! c size) (set! acc (cons c acc)) (set! a (fx+ a size)))
          (define (add-entry! off)
            (unless (hashtable-ref new-offs off #f)
              (let ([h (assv off headers)])
                (when h (for-each (lambda (c) (add! c ptr-bytes)) (cdr h))))
              (hashtable-set! new-offs off a)
              (add! (cons 'long 0) 4)))
          (for-each add-entry! (list-sort fx< (apply append (vector->list piece-entries))))
          (let ([ht (make-eq-hashtable)]) ; literal value -> list of (kind n . new-offset)
            (do ([k 0 (fx+ k 1)]) ((fx= k n))
              (when (fx= (instr-op (item-instr k)) (constant pb-literal))
                (let* ([off (fx+ (item-off k) instr-bytes)]
                       [r (or (lit-target off) (sorry! 'wasm32 "literal without relocation"))]
                       [d (car r)] [x (cadr r)]
                       [code? (eq? (car x) 'code)]
                       [key (cond [code? x] [(eq? (car x) 'closure) (cdr x)] [else (cadr x)])]
                       [kind (if code? 'code (car x))]
                       [old (find (lambda (e) (and (eq? (car e) kind) (eqv? (cadr e) d)))
                                  (hashtable-ref ht key '()))])
                  (if old
                      (hashtable-set! new-offs off (cddr old))
                      (begin
                        (hashtable-update! ht key (lambda (l) (cons (cons* kind d a) l)) '())
                        (hashtable-set! new-offs off a)
                        (add! (cons 'long 0) ptr-bytes)
                        (set! acc (cons (list 'pb-abs d x) acc))))))))
          (set! new-size a)
          (reverse acc)))

      ;; Translates one piece: the blocks whose leaders are in [lo, hi),
      ;; where `hi` is #f for the last piece. Returns a bytevector for
      ;; the function body.
      ;; `n-local` is the number of leading entries that a transfer
      ;; within the function can reach; transfers to other entries go
      ;; through the target's function
      (define (translate-piece lo hi entries n-local)
        (define (in-piece? off) (and (fx>= off lo) (or (not hi) (fx< off hi))))
        (define p-leaders (list->vector (filter in-piece? (vector->list leaders))))
        (define n-entries (length entries))
        (define n-blocks (vector-length p-leaders))
        ;; Nodes of the control-flow graph are entry stubs (0 to
        ;; n-entries-1), which load registers, then blocks, then a root
        ;; `root` that dispatches to entry stubs
        (define n-targets (fx+ n-entries n-blocks))
        (define root n-targets)
        (define n-nodes (fx+ n-targets 1)) ; grows as nodes are copied
        (define leader->block
          (let ([ht (make-eqv-hashtable)])
            (do ([j 0 (fx+ j 1)]) ((fx= j n-blocks) ht) (hashtable-set! ht (vector-ref p-leaders j) j))))
        (define (target-node off) ; node for a branch target in this piece, or #f
          (and (in-piece? off)
               (let ([j (hashtable-ref leader->block off #f)])
                 (and j (fx+ n-entries j)))))
        (define entry-targets (map target-node entries))
        (define local-entries? (fx> n-local 0))
        (define initial-local-targets (list-head entry-targets n-local))
        ;; For each block: instructions to emit as [start, end) item
        ;; indices, and how the block ends: (goto off), (cond kind
        ;; true-off false-off), or (stop unreachable?)
        (define block-start (make-vector n-blocks 0))
        (define block-end (make-vector n-blocks 0))
        (define block-term (make-vector n-blocks #f))
        (define _scan
          (do ([j 0 (fx+ j 1)]) ((fx= j n-blocks))
            (let* ([start (vector-ref p-leaders j)]
                   [next (if (fx< (fx+ j 1) n-blocks) (vector-ref p-leaders (fx+ j 1)) hi)]
                   [k0 (hashtable-ref off->k start #f)])
              (define (done! end term)
                (vector-set! block-start j k0)
                (vector-set! block-end j end)
                (vector-set! block-term j term))
              (let loop ([k k0])
                (cond
                  [(fx= k n) (done! k '(stop #t))] ; falls off the end of the code
                  [(and next (fx= (item-off k) next)) (done! k `(goto ,next))]
                  [(and (fx> k k0) (not (fx= (item-off k) (item-end (fx- k 1)))))
                   (done! k '(stop #t))] ; falls into an rp header, which should not happen
                  [else
                   (let* ([instr (item-instr k)] [info (op-info instr)])
                     (case (car info)
                       [(b-imm)
                        (done! k (if (eq? (cadr info) 'always)
                                     `(goto ,(branch-target k))
                                     `(cond ,(cadr info) ,(branch-target k) ,(item-end k))))]
                       [(b* return) (done! (fx+ k 1) '(stop #f))]
                       [(b-reg)
                        (cond
                          [(not (eq? (cadr info) 'always)) (loop (fx+ k 1))]
                          [(let ([t (known-jump-target k)]) (and (fixnum? t) t))
                           ;; a jump to an entry of this code object: a branch
                           => (lambda (t) (done! k `(goto ,t)))]
                          [else (done! (fx+ k 1) '(stop #f))])]
                       [else (loop (fx+ k 1))]))])))))
        ;; For each node other than `root`: the block that it runs, or #f
        ;; for an entry stub, and its arms, where an arm is a node, (exit
        ;; off) for a branch to another piece, or #f for an invalid
        ;; branch. A node can be a copy of a block's node, made to keep
        ;; the graph reducible.
        (define node-block
          (let ([v (make-vector n-nodes #f)])
            (do ([j 0 (fx+ j 1)]) ((fx= j n-blocks) v) (vector-set! v (fx+ n-entries j) j))))
        (define (arm-for off)
          (or (target-node off)
              (and (hashtable-ref off->k off #f) (list 'exit off))))
        (define node-arms
          (let ([v (make-vector n-nodes '())])
            (do ([i 0 (fx+ i 1)]) ((fx= i n-entries))
              (vector-set! v i (list (list-ref entry-targets i))))
            (do ([j 0 (fx+ j 1)]) ((fx= j n-blocks) v)
              (vector-set! v (fx+ n-entries j)
                           (let ([term (vector-ref block-term j)])
                             (case (car term)
                               [(goto) (list (arm-for (cadr term)))]
                               [(cond) (list (arm-for (caddr term)) (arm-for (cadddr term)))]
                               [else '()]))))))
        (define (add-node! j arms)
          (let ([x n-nodes] [grow (lambda (v) (let ([new (make-vector (fx+ n-nodes 1) #f)])
                                                 (do ([i 0 (fx+ i 1)]) ((fx= i n-nodes) new)
                                                   (vector-set! new i (vector-ref v i)))))])
            (set! node-block (grow node-block))
            (set! node-arms (grow node-arms))
            (vector-set! node-block x j)
            (vector-set! node-arms x arms)
            (set! n-nodes (fx+ x 1))
            x))
        (define (node-size x)
          (let ([j (vector-ref node-block x)])
            (if j (fx+ 1 (fx- (vector-ref block-end j) (vector-ref block-start j))) 1)))

        ;; Additional dispatch targets of `root`, which are reached by
        ;; setting `L-pc` to n-entries plus the target's position and
        ;; branching to `root`: the blocks for entries when transfers to
        ;; entries stay local, and nodes whose in-edges are all routed
        ;; through `root` to make the graph reducible
        (define dispatch '())
        (define dispatch-index (make-eqv-hashtable)) ; node -> `L-pc` value
        (define forced (make-eqv-hashtable))         ; node -> #t
        (define (add-dispatch! v)
          (unless (hashtable-ref dispatch-index v #f)
            (hashtable-set! dispatch-index v (fx+ n-entries (length dispatch)))
            (set! dispatch (append dispatch (list v)))))
        (define _local (for-each add-dispatch! initial-local-targets))
        (define (succs x)
          (cond
            [(fx= x root) (append (iota n-entries) dispatch)]
            [else (filter (lambda (v) (and (fixnum? v) (not (hashtable-ref forced v #f))))
                          (vector-ref node-arms x))]))

        ;; Reverse postorder and dominators (by the algorithm of Cooper,
        ;; Harvey, and Kennedy)
        (define rpo #f) ; #f for an unreachable node
        (define order '())
        (define preds #f)
        (define idom #f)
        (define (compute-structure!)
          (set! rpo (make-vector n-nodes #f))
          (set! preds (make-vector n-nodes '()))
          (set! idom (make-vector n-nodes #f))
          (let ([visited (make-vector n-nodes #f)] [post '()])
            (let dfs ([x root])
              (vector-set! visited x #t)
              (for-each (lambda (v) (unless (vector-ref visited v) (dfs v))) (succs x))
              (set! post (cons x post)))
            (set! order post))
          (let loop ([l order] [i 0])
            (unless (null? l) (vector-set! rpo (car l) i) (loop (cdr l) (fx+ i 1))))
          (for-each (lambda (x)
                      (for-each (lambda (v) (vector-set! preds v (cons x (vector-ref preds v))))
                                (succs x)))
                    order)
          (vector-set! idom root root)
          (let ()
            (define (intersect a b)
              (cond
                [(fx= a b) a]
                [(fx> (vector-ref rpo a) (vector-ref rpo b)) (intersect (vector-ref idom a) b)]
                [else (intersect a (vector-ref idom b))]))
            (let loop ()
              (let ([changed? #f])
                (for-each (lambda (b)
                            (unless (fx= b root)
                              (let ([new (fold-left (lambda (new p)
                                                      (if (vector-ref idom p)
                                                          (if new (intersect p new) p)
                                                          new))
                                                    #f
                                                    (vector-ref preds b))])
                                (unless (eqv? new (vector-ref idom b))
                                  (vector-set! idom b new)
                                  (set! changed? #t)))))
                          order)
                (when changed? (loop))))))
        (define (dominates? v u)
          (let loop ([u u])
            (cond
              [(fx= u v) #t]
              [(fx= u root) #f]
              [else (loop (vector-ref idom u))])))
        ;; targets of retreating edges that are not back edges
        (define (irreducible-targets)
          (fold-left (lambda (acc u)
                       (fold-left (lambda (acc v)
                                    (if (and (fx<= (vector-ref rpo v) (vector-ref rpo u))
                                             (not (dominates? v u))
                                             (not (memv v acc)))
                                        (cons v acc)
                                        acc))
                                  acc
                                  (succs u)))
                     '()
                     order))
        ;; Makes the graph reducible around `v`, the target of a
        ;; retreating edge that is not a back edge, by node splitting:
        ;; the strongly connected region that contains `v` gets a single
        ;; entry, its header, and each other entry gets its own copy of
        ;; the nodes that it reaches in the region without passing
        ;; through the header. Typically, the extra entry is a return
        ;; point within a loop, such as after a slow-path call. Returns
        ;; #f if the copies would be too large.
        (define split-budget max-split-instrs)
        (define (split! v)
          (define (reach start next stop?)
            (let ([seen (make-eqv-hashtable)])
              (let loop ([x start])
                (unless (or (hashtable-ref seen x #f) (stop? x))
                  (hashtable-set! seen x #t)
                  (for-each loop (next x))))
              seen))
          ;; `excluded` holds headers of enclosing regions, so a region
          ;; with a single entry is searched for an irreducible region
          ;; within it
          (let split ([excluded '()])
           (let* ([out? (lambda (x) (or (fx= x root) (memv x excluded)))]
                 [fwd (reach v succs out?)]
                 [bwd (reach v (lambda (x) (vector-ref preds x)) out?)]
                 [in? (lambda (x) (and (hashtable-ref fwd x #f) (hashtable-ref bwd x #f)))]
                 [outside-preds (lambda (x) (filter (lambda (p) (not (in? p))) (vector-ref preds x)))]
                 [entries (filter (lambda (x) (and (in? x) (pair? (outside-preds x)))) order)]
                 ;; header: prefer an entry that is reached from a block,
                 ;; as opposed to only through `root` or an entry stub
                 [header (or (find (lambda (x)
                                     (exists (lambda (p) (and (not (fx= p root)) (vector-ref node-block p)))
                                             (outside-preds x)))
                                   entries)
                             (car entries))]
                 [others (remv header entries)])
            (cond
             [(null? others)
              (and (not (fx= header v))
                   (split (cons header excluded)))]
             [else
             (let* (
                 [regions (map (lambda (w)
                                 (let ([r (reach w succs (lambda (x) (or (fx= x header) (not (in? x)))))])
                                   (filter (lambda (x) (hashtable-ref r x #f)) order)))
                               others)]
                 [size (apply fx+ (map (lambda (r) (apply fx+ (map node-size r))) regions))])
            (and (fx<= size split-budget)
                 ;; a forced node is reached through `root` by its
                 ;; dispatch index, so it is not redirected
                 (not (exists (lambda (w) (hashtable-ref forced w #f)) others))
                 (begin
                   (set! split-budget (fx- split-budget size))
                   (for-each
                    (lambda (w region)
                      (let ([copy (make-eqv-hashtable)])
                        (for-each (lambda (x) (hashtable-set! copy x (add-node! (vector-ref node-block x) '()))) region)
                        (let ([map-arm (lambda (a) (or (and (fixnum? a) (hashtable-ref copy a #f)) a))])
                          (for-each (lambda (x)
                                      (vector-set! node-arms (hashtable-ref copy x #f)
                                                   (map map-arm (vector-ref node-arms x))))
                                    region)
                          ;; redirect branches from outside the region to the copy of `w`
                          (let ([w2 (hashtable-ref copy w #f)])
                            (for-each (lambda (p)
                                        (if (fx= p root)
                                            (let ([i (hashtable-ref dispatch-index w #f)])
                                              (hashtable-delete! dispatch-index w)
                                              (hashtable-set! dispatch-index w2 i)
                                              (set! dispatch (map (lambda (d) (if (eqv? d w) w2 d)) dispatch)))
                                            (vector-set! node-arms p
                                                         (map (lambda (a) (if (eqv? a w) w2 a))
                                                              (vector-ref node-arms p)))))
                                      (outside-preds w))))))
                    others regions)
                   #t)))]))))
        (define _structure
          (let loop ()
            (compute-structure!)
            (let ([bad (irreducible-targets)])
              (unless (null? bad)
                (unless (split! (car bad))
                  (for-each (lambda (v) (hashtable-set! forced v #t) (add-dispatch! v)) bad))
                (loop)))))
        ;; local entries in dispatch order, after any splitting
        (define local-targets (list-head dispatch n-local))
        (define loop-header (make-vector n-nodes #f))
        (define merge (make-vector n-nodes #f))
        (define _headers
          (let ([forward-in (make-vector n-nodes 0)])
            (for-each (lambda (u)
                        (for-each (lambda (v)
                                    (if (fx<= (vector-ref rpo v) (vector-ref rpo u))
                                        (vector-set! loop-header v #t)
                                        (vector-set! forward-in v (fx+ 1 (vector-ref forward-in v)))))
                                  (succs u)))
                      order)
            (do ([v 0 (fx+ v 1)]) ((fx= v n-nodes))
              (vector-set! merge v (fx>= (vector-ref forward-in v) 2)))
            (unless (null? dispatch) (vector-set! loop-header root #t))))
        ;; `root` uses `br_table` unless it has a single successor
        (define root-dispatches? (fx> (length (succs root)) 1))
        ;; Children in the dominator tree that are placed in blocks after
        ;; a node, highest reverse-postorder number first; other children
        ;; are inlined where they are reached
        (define block-children
          (let ([v (make-vector n-nodes '())])
            (for-each (lambda (x)
                        (unless (fx= x root)
                          (let ([d (vector-ref idom x)])
                            (when (or (vector-ref merge x) (and (fx= d root) root-dispatches?))
                              (vector-set! v d (cons x (vector-ref v d)))))))
                      order)
            (vector-map (lambda (l) (list-sort (lambda (a b) (fx> (vector-ref rpo a) (vector-ref rpo b))) l))
                        v)))

        ;; Register sets are bitmasks: bits 0 to n-regs-1 for registers
        ;; and higher bits for fp registers. The body is emitted twice:
        ;; the first time (`an` is #f) records register uses,
        ;; definitions, and control transfers per node; `analyze` turns
        ;; that into the register sets to load at each entry, store at
        ;; each exit, and reload after each C call, which the second
        ;; emission uses. Control flow is structured following Ramsey's
        ;; "Beyond Relooper": a loop header's subtree in the dominator
        ;; tree is wrapped in `loop`, and merge nodes are placed after
        ;; `block`s that branches exit.
        (define (emit-body o an)
          (define cur root)    ; current node
          (define extra 0)  ; `if` nesting within the current node
          (define site 0)   ; counter for exits and calls
          (define events (make-vector n-nodes '())) ; per node, most recent first
          (define (ev! e) (unless (or an (fx= cur root)) (vector-set! events cur (cons e (vector-ref events cur)))))
          ;; enclosing Wasm control frames, innermost first: (loop . node)
          ;; for a loop header, (block . node) for a block followed by
          ;; node, or `if`
          (define ctx '())
          (define (push! f) (set! ctx (cons f ctx)))
          (define (pop!) (set! ctx (cdr ctx)))
          (define (depth-of f)
            (let loop ([c ctx] [d 0])
              (cond
                [(null? c) (sorry! 'wasm32 "missing branch target ~s" f)]
                [(equal? (car c) f) d]
                [else (loop (cdr c) (fx+ d 1))])))
          (define (br f) (op #x0C) (uleb o (depth-of f)))
          (define (next-site!) (let ([s site]) (set! site (fx+ s 1)) s))
          ;; registers that can be live at the next exit, from a live mark
          (define live-mask -1)
          (define (take-live-mask!) (let ([m live-mask]) (set! live-mask -1) m))
          (define (store-set s) (if an (vector-ref (car an) s) 0))
          (define (reload-set s) (if an (vector-ref (cadr an) s) 0))
          (define (load-set t) (if an (vector-ref (caddr an) t) 0))
          (define (op b) (put-u8 o b))
          (define (get l) (op #x20) (uleb o l))
          (define (set l) (op #x21) (uleb o l))
          (define (i32 n) (op #x41) (sleb o (s32 n)))
          (define (mem opcode offset) (op opcode) (uleb o 0) (uleb o offset)) ; alignment hint 0
          (define (atomic opcode) (op #xFE) (uleb o opcode) (uleb o 2) (uleb o 0)) ; i32, natural alignment
          (define mem/a mem)
          (define (get-r k) (ev! (cons 'use (bit k))) (get (R k)))
          (define (set-r k) (ev! (cons 'def (bit k))) (set (R k)))
          (define (get-f k) (ev! (cons 'use (bit (fx+ n-regs k)))) (get (F k)))
          (define (set-f k) (ev! (cons 'def (bit (fx+ n-regs k)))) (set (F k)))
          (define nonlocal-exit? #f) ; set for an exit to a known target in other code
          (define direct-literal #f) ; set for an exit that can be a direct call
          (define (emit-exit) ; target address on stack
            (let ([s (next-site!)] [mask (take-live-mask!)] [local? (and local-entries? (not nonlocal-exit?))] [lit direct-literal])
              (set! nonlocal-exit? #f)
              (set! direct-literal #f)
              ;; registers outside `mask` are dead at the target, so they
              ;; need not be kept in locals for a local transfer or stored
              ;; for a non-local one
              (when local? (ev! (list 'goto-entries mask)))
              (ev! (list 'exit s (fx> extra 0) mask))
              (set L-ret)
              (when local?
                ;; target is a local entry of this code object: go directly
                ;; to the block for the entry, since registers are in locals
                (get L-ret) (get L-base) (op #x6B) (i32 new-size) (op #x49)
                (op #x04) (op #x40) (push! 'if)
                (get L-ret) (mem #x28 0) (i32 slot-entries) (op #x71) (set L-t0)
                (get L-t0) (i32 n-local) (op #x49)
                (op #x04) (op #x40) (push! 'if)
                (get L-t0) (i32 n-entries) (op #x6A) (set L-pc)
                (br (cons 'loop root))
                (pop!) (op #x0B)
                (pop!) (op #x0B))
              (emit-store-regs (store-set s))
              ;; otherwise, tail call the target's function
              (if lit
                  (emit-direct-call lit)
                  (emit-indirect-call))))
          (define (emit-direct-call lit)
            (get L-ms) (get L-ret) (for-each (lambda (k) (get (R k))) param-regs)
            (op #x12) ; return_call
            (when an
              (set! direct-calls (cons (cons* current-piece (port-position o) (new-off lit)) direct-calls)))
            ;; function index, to be patched
            (put-u8 o #x80) (put-u8 o #x80) (put-u8 o #x80) (put-u8 o #x80) (put-u8 o 0))
          (define (emit-indirect-call)
            (get L-ret) (mem #x28 0) (set L-t0)
            (when threaded?
              ;; if the slot is beyond this thread's table, return to
              ;; `S_pb_interp` via a helper that grows the table; getting
              ;; the table's size takes several loads, so first check
              ;; whether the slot is in the part that is always present
              (get L-t0) (i32 (bitwise-arithmetic-shift-left (constant wasm32-initial-table-size) entry-sub-bits))
              (op #x4F) (op #x04) (op #x40) (push! 'if) ; i32.ge_u
              (get L-t0) (i32 entry-sub-bits) (op #x76)
              (op #xFC) (uleb o 16) (uleb o code-table) ; table.size
              (op #x49) (op #x45)
              (op #x04) (op #x40) (push! 'if)
              (get L-ms) (get L-ret) (for-each (lambda (k) (get (R k))) param-regs)
              (op #x23) (uleb o 0) (mem #x28 (fx* helper-resync 4))
              (op #x13) (uleb o 0) (uleb o 0) ; return_call_indirect via table 0
              (pop!) (op #x0B)
              (pop!) (op #x0B))
            (get L-ms) (get L-ret) (for-each (lambda (k) (get (R k))) param-regs)
            (get L-t0) (i32 entry-sub-bits) (op #x76)
            (op #x13) (uleb o 0) (uleb o code-table)) ; return_call_indirect
          (define (emit-exit-at off)
            (get L-base) (i32 (new-off off)) (op #x6A)
            (emit-exit))
          (define (emit-c-return)
            (let ([s (next-site!)])
              (ev! (list 'return s (fx> extra 0)))
              (emit-store-regs (store-set s))
              (i32 0)
              (op #x0F)))
          (define (emit-if-then thunk) ; condition on stack
            (op #x04) (op #x40) (push! 'if)
            (set! extra (fx+ extra 1))
            (thunk)
            (set! extra (fx- extra 1))
            (pop!) (op #x0B))
          (define (in-set? mask k) (bitwise-bit-set? mask k))
          (define (emit-store-regs mask)
            (do ([k 0 (fx+ k 1)]) ((fx= k n-regs))
              (when (in-set? mask k)
                (get L-ms) (get (R k)) (mem #x36 (fx+ regs-offset (fx* k 4)))))
            (do ([k 0 (fx+ k 1)]) ((fx= k n-fpregs))
              (when (in-set? mask (fx+ n-regs k))
                (get L-ms) (get (F k)) (mem #x39 (fx+ fpregs-offset (fx* k 8))))))
          (define (emit-load-regs mask)
            (do ([k 0 (fx+ k 1)]) ((fx= k n-regs))
              (when (in-set? mask k)
                (get L-ms) (mem #x28 (fx+ regs-offset (fx* k 4))) (set (R k))))
            (do ([k 0 (fx+ k 1)]) ((fx= k n-fpregs))
              (when (in-set? mask (fx+ n-regs k))
                (get L-ms) (mem #x2B (fx+ fpregs-offset (fx* k 8))) (set (F k)))))
          (define (emit-flag-test kind) ; leaves condition on stack
            (case kind
              [(fals) (get L-flag) (op #x45)]
              [(true) (get L-flag)]
              [else (sorry! 'wasm32 "bad branch kind")]))
          (define (emit-addr instr kind) ; address for ld/st
            (case kind
              [(reg) (get-r (drr-reg1 instr)) (get-r (drr-reg2 instr)) (op #x6A) 0]
              [else
               (let ([imm (drr-imm instr)])
                 (get-r (drr-reg1 instr))
                 (cond
                   [(fx>= imm 0) imm]
                   [else (i32 imm) (op #x6A) 0]))]))
          ;; calls a C function with registers synced to the machine
          ;; state, since C code can access them
          (define (emit-c-call proto push-args! push-proc!)
            (let ([s (next-site!)])
              (emit-store-regs (store-set s))
              (push-args!)
              (push-proc!)
              (ev! (list 'call s))
              (op #x11) (uleb o (type-index proto)) (uleb o 0)
              ;; stash result, reload registers, then install result
              (case (car proto)
                [(void) (void)]
                [(double) (set L-ftmp)]
                [else (set L-t2)])
              (emit-load-regs (reload-set s))
              (case (car proto)
                [(void) (void)]
                [(double) (get L-ftmp) (set-f 1)]
                [else (get L-t2) (set-r 9)])))
          ;; With threads, each thread has its own copy of table 0, so
          ;; before a C function might call a callable, the thread's
          ;; table catches up with callables made by other threads, if
          ;; the version of callables is not the one that the thread
          ;; context records
          (define (emit-callables-check)
            (when threaded?
              (op #x23) (uleb o 0) ; global.get helpers
              (mem #x28 (fx* helper-callable-version 4))
              (get L-ms) (mem #x28 seen-offset)
              (op #x47) ; i32.ne
              (op #x04) (op #x40) ; if
              (emit-raw-helper-call '(void) helper-callable-sync)
              (op #x0B)))
          (define (emit-call instr)
            (emit-callables-check)
            (let ([proto (prototype-for (di-imm instr))])
              (emit-c-call
               proto
               (lambda ()
                 (let loop ([args (cdr proto)] [int 0] [fp 0])
                   (unless (null? args)
                     (case (car args)
                       [(double) (get-f (fx+ 1 fp)) (loop (cdr args) int (fx+ fp 1))]
                       [(int64)
                        (get-r (fx+ 9 int)) (op #xAD)
                        (get-r (fx+ 9 int 1)) (op #xAD) (op #x42) (sleb o 32) (op #x86)
                        (op #x84)
                        (loop (cdr args) (fx+ int 2) fp)]
                       [else (get-r (fx+ 9 int)) (loop (cdr args) (fx+ int 1) fp)]))))
               (lambda () (get-r (d-dest instr))))))
          (define (emit-helper-call proto helper push-args!)
            (emit-c-call
             proto
             push-args!
             (lambda ()
               (op #x23) (uleb o 0) ; global.get helpers
               (mem #x28 (fx* helper 4)))))
          ;; calls a helper without syncing registers
          (define (emit-raw-helper-call proto helper)
            (op #x23) (uleb o 0) ; global.get helpers
            (mem #x28 (fx* helper 4))
            (op #x11) (uleb o (type-index proto)) (uleb o 0))
          ;; a call through table 0 with a function type that is
          ;; added to the module; the type index is written as a
          ;; 5-byte LEB128 to be patched by the kernel
          (define (emit-call-extra-type bytes)
            (let ([i (extra-type-index bytes)])
              (op #x11)
              (when an
                (set! extra-sites (cons (cons* current-piece (port-position o) i) extra-sites)))
              (do ([j 0 (fx+ j 1)]) ((fx= j 4))
                (put-u8 o (fxior #x80 (fxand (fxsra i (fx* 7 j)) #x7F))))
              (put-u8 o (fxand (fxsra i 28) #x7F))
              (uleb o 0)))
          (define (emit-load-scalar t offset) ; address on stack
            (cond
              [(typerep=? t (constant ffi-typerep-sint8)) (mem #x2C offset)]
              [(typerep=? t (constant ffi-typerep-uint8)) (mem #x2D offset)]
              [(typerep=? t (constant ffi-typerep-sint16)) (mem #x2E offset)]
              [(typerep=? t (constant ffi-typerep-uint16)) (mem #x2F offset)]
              [(eqv? (wasm-type t) I64) (mem #x29 offset)]
              [(eqv? (wasm-type t) F32) (mem #x2A offset)]
              [(eqv? (wasm-type t) F64) (mem #x2B offset)]
              [else (mem #x28 offset)]))
          (define (emit-store-scalar t offset) ; address and value on stack
            (case (scalar-layout t)
              [(1) (mem #x3A offset)]
              [(2) (mem #x3B offset)]
              [else
               (cond
                 [(eqv? (wasm-type t) I64) (mem #x37 offset)]
                 [(eqv? (wasm-type t) F32) (mem #x38 offset)]
                 [(eqv? (wasm-type t) F64) (mem #x39 offset)]
                 [else (mem #x36 offset)])]))
          ;; an arena value of scalar type `t`, which is a word for a
          ;; small integer and a double for a float
          (define (emit-arena-scalar t offset promote-float?)
            (get L-ms)
            (cond
              [(typerep=? t (constant ffi-typerep-float))
               (mem #x2B offset)
               (unless promote-float? (op #xB6))] ; f32.demote_f64
              [(eqv? (wasm-type t) I64) (mem #x29 offset)]
              [(typerep=? t (constant ffi-typerep-double)) (mem #x2B offset)]
              [else
               (mem #x28 offset)
               (cond
                 [(typerep=? t (constant ffi-typerep-sint8)) (op #xC0)]
                 [(typerep=? t (constant ffi-typerep-uint8)) (i32 #xFF) (op #x71)]
                 [(typerep=? t (constant ffi-typerep-sint16)) (op #xC1)]
                 [(typerep=? t (constant ffi-typerep-uint16)) (i32 #xFFFF) (op #x71)])]))
          (define (emit-ffi-call instr types)
            (let*-values ([(n-fixed adjust-active? save-errno? res result-as-arg? args fixed variadic
                                    varargs? sret? res-scalar va-size va-items params results)
                           (ffi-signature types call-arena-offset)]
                          [(copies) (filter (lambda (a) (eq? (car (car a)) 'copy)) args)]
                          [(use-stack?) (or varargs? (pair? copies))]
                          [(s) (next-site!)])
              (emit-callables-check)
              (emit-store-regs (store-set s))
              (when use-stack?
                (emit-raw-helper-call '(uptr) helper-stack-get)
                (set L-t3))
              ;; copy compound arguments to the stack, replacing the
              ;; pointers in the arena
              (for-each (lambda (a)
                          (let ([off (cadr a)] [size (cadr (car a))])
                            (i32 size) (emit-raw-helper-call '(uptr uptr) helper-stack-alloc) (set L-t1)
                            (get L-t1) (get L-ms) (mem #x28 off) (i32 size)
                            (op #xFC) (uleb o 10) (uleb o 0) (uleb o 0) ; memory.copy
                            (get L-ms) (get L-t1) (mem #x36 off)))
                        copies)
              ;; fill the buffer for variable arguments
              (when varargs?
                (i32 (fxmax va-size 4)) (emit-raw-helper-call '(uptr uptr) helper-stack-alloc) (set L-t2)
                (for-each (lambda (item)
                            (let* ([a (car item)] [off (cadr item)] [t (caddr item)] [c (car a)])
                              (get L-t2)
                              (case (car c)
                                [(scalar) (emit-arena-scalar t (cadr a) (cadddr item))]
                                [(copy) (get L-ms) (mem #x28 (cadr a))]
                                [else ; ref
                                 (get L-ms) (mem #x28 (cadr a))
                                 (emit-load-scalar (cadr c) 0)
                                 (when (and (cadddr item) (typerep=? (cadr c) (constant ffi-typerep-float)))
                                   (op #xBB))]) ; f64.promote_f32
                              (emit-store-scalar (if (fx< (scalar-layout t) 4) (constant ffi-typerep-uint32) t) off)))
                          va-items))
              ;; the result pointer, which is read before the call, since
              ;; a callable can reuse the arena
              (when (eq? (car res) 'ref)
                (get L-ms) (mem #x28 call-arena-offset) (set L-t1))
              (when adjust-active?
                (emit-raw-helper-call '(void) helper-deactivate))
              ;; arguments
              (when sret?
                (get L-ms) (mem #x28 call-arena-offset))
              (for-each (lambda (a)
                          (let ([c (car a)] [off (cadr a)])
                            (case (car c)
                              [(skip) (void)]
                              [(scalar) (emit-arena-scalar (cadr c) off #f)]
                              [(copy) (get L-ms) (mem #x28 off)]
                              [else (get L-ms) (mem #x28 off) (emit-load-scalar (cadr c) 0)])))
                        fixed)
              (when varargs? (get L-t2))
              (get-r (d-dest instr))
              (ev! (list 'call s))
              (emit-call-extra-type (append (list #x60 (length params)) params
                                            (list (length results)) results))
              ;; stash the result
              (when res-scalar
                (let ([w (wasm-type res-scalar)])
                  (cond
                    [(eqv? w I64) (set L-i64)]
                    [(eqv? w F32) (op #xBB) (set L-ftmp)]
                    [(eqv? w F64) (set L-ftmp)]
                    [else (set L-t2)])))
              (when save-errno?
                (emit-raw-helper-call '(void) helper-save-errno))
              (when adjust-active?
                (emit-raw-helper-call '(void) helper-activate))
              (when use-stack?
                (get L-t3) (emit-raw-helper-call '(void uptr) helper-stack-restore))
              ;; deliver the result
              (when res-scalar
                (let ([w (wasm-type res-scalar)])
                  (define (get-result)
                    (cond
                      [(eqv? w I64) (get L-i64)]
                      [(eqv? w F32) (get L-ftmp) (op #xB6)]
                      [(eqv? w F64) (get L-ftmp)]
                      [else (get L-t2)]))
                  (cond
                    [(eq? (car res) 'ref)
                     ;; store through the result pointer
                     (get L-t1)
                     (get-result)
                     (emit-store-scalar res-scalar 0)]
                    [else
                     ;; store in the arena as a word or double
                     (get L-ms)
                     (cond
                       [(eqv? w F32) (get L-ftmp) (mem #x39 call-arena-offset)]
                       [(eqv? w I64) (get L-i64) (mem #x37 call-arena-offset)]
                       [(eqv? w F64) (get L-ftmp) (mem #x39 call-arena-offset)]
                       [else
                        (get L-t2)
                        (cond
                          [(typerep=? res-scalar (constant ffi-typerep-sint8)) (op #xC0)]
                          [(typerep=? res-scalar (constant ffi-typerep-uint8)) (i32 #xFF) (op #x71)]
                          [(typerep=? res-scalar (constant ffi-typerep-sint16)) (op #xC1)]
                          [(typerep=? res-scalar (constant ffi-typerep-uint16)) (i32 #xFFFF) (op #x71)])
                        (mem #x36 call-arena-offset)])])))
              (emit-load-regs (reload-set s))))
          (define (emit-instr k)
            ;; returns #t if control can fall through
            (let* ([off (item-off k)] [instr (item-instr k)] [info (op-info instr)])
              (case (car info)
                [(nop)
                 ;; a live mark's payload is a register set (see "pb.ss")
                 (let ([payload (bitwise-and (i-imm instr) #xFFFFFF)])
                   (unless (eqv? payload 0)
                     (set! live-mask payload)))
                 #t]
                [(literal)
                 (get L-base) (mem #x28 (new-off (fx+ off instr-bytes))) (set-r (d-dest instr)) #t]
                [(mov16)
                 (let ([keep? (cadr info)] [shift (caddr info)] [d (d-dest instr)] [imm (di-imm/u instr)])
                   (cond
                     [(fx>= shift 2) (unless keep? (i32 0) (set-r d))]
                     [else
                      (let ([v (bitwise-arithmetic-shift-left imm (fx* 16 shift))])
                        (cond
                          [keep? (get-r d) (i32 v) (op #x72) (set-r d)]
                          [else (i32 v) (set-r d)]))]))
                 #t]
                [(mov)
                 (let ([d (d-dest instr)] [s (dr-reg instr)])
                   (case (cadr info)
                     [(i->i) (get-r s) (set-r d)]
                     [(d->d) (get-f s) (set-f d)]
                     [(i->d) (get-r s) (op #xB7) (set-f d)]
                     [(d->i) (get-f s) (op #xFC) (uleb o 2) (set-r d)]
                     [(s->d) (get-f s) (op #xBD) (op #xA7) (op #xBE) (op #xBB) (set-f d)]
                     [(d->s)
                      (get-f d) (op #xBD) (op #x42) (sleb o -4294967296) (op #x83)
                      (get-f s) (op #xB6) (op #xBC) (op #xAD)
                      (op #x84) (op #xBF) (set-f d)]
                     [(d->s->d) (get-f s) (op #xB6) (op #xBB) (set-f d)]
                     [(i-i-bits->d-bits)
                      (get-r (drr-reg1 instr)) (op #xAD)
                      (get-r (drr-reg2 instr)) (op #xAD) (op #x42) (sleb o 32) (op #x86)
                      (op #x84) (op #xBF) (set-f d)]
                     [(d-lo-bits->i-bits) (get-f s) (op #xBD) (op #xA7) (set-r d)]
                     [(d-hi-bits->i-bits) (get-f s) (op #xBD) (op #x42) (sleb o 32) (op #x88) (op #xA7) (set-r d)]))
                 #t]
                [(binop)
                 (get-r (drr-reg1 instr))
                 (if (eq? (caddr info) 'reg) (get-r (drr-reg2 instr)) (i32 (drr-imm instr)))
                 (op (cadr info))
                 (set-r (d-dest instr))
                 #t]
                [(sigop)
                 (get-r (drr-reg1 instr)) (set L-t0)
                 (if (eq? (caddr info) 'reg) (get-r (drr-reg2 instr)) (i32 (drr-imm instr)))
                 (set L-t1)
                 (case (cadr info)
                   [(add)
                    (get L-t0) (get L-t1) (op #x6A) (set L-t2)
                    (get L-t2) (get L-t0) (op #x73) (get L-t2) (get L-t1) (op #x73) (op #x71)
                    (i32 31) (op #x76) (set L-flag)]
                   [(sub)
                    (get L-t0) (get L-t1) (op #x6B) (set L-t2)
                    (get L-t0) (get L-t1) (op #x73) (get L-t0) (get L-t2) (op #x73) (op #x71)
                    (i32 31) (op #x76) (set L-flag)]
                   [(mul)
                    (get L-t0) (op #xAC) (get L-t1) (op #xAC) (op #x7E) (set L-i64)
                    (get L-i64) (op #xA7) (set L-t2)
                    (get L-i64) (get L-t2) (op #xAC) (op #x52) (set L-flag)]
                   [(subz)
                    (get L-t0) (get L-t1) (op #x6B) (set L-t2)
                    (get L-t2) (op #x45) (set L-flag)]
                   [(subp)
                    (get L-t0) (get L-t1) (op #x6B) (set L-t2)
                    (get L-t2) (i32 0) (op #x4A) (set L-flag)])
                 (get L-t2) (set-r (d-dest instr))
                 #t]
                [(cmp)
                 (get-r (d-dest instr))
                 (if (eq? (caddr info) 'reg) (get-r (dr-reg instr)) (i32 (di-imm instr)))
                 (case (cadr info)
                   [(cs) (op #x71) (i32 0) (op #x47)]
                   [(cc) (op #x71) (op #x45)]
                   [else (op (cadr info))])
                 (set L-flag)
                 #t]
                [(fpbinop)
                 (get-f (drr-reg1 instr)) (get-f (drr-reg2 instr)) (op (cadr info)) (set-f (d-dest instr)) #t]
                [(fpsqrt)
                 (get-f (dr-reg instr)) (op #x9F) (set-f (d-dest instr)) #t]
                [(fpcmp)
                 (get-f (d-dest instr)) (get-f (dr-reg instr)) (op (cadr info)) (set L-flag) #t]
                [(not)
                 (if (eq? (cadr info) 'reg)
                     (begin (get-r (dr-reg instr)) (i32 -1) (op #x73))
                     (i32 (bitwise-not (di-imm instr))))
                 (set-r (d-dest instr))
                 #t]
                [(rev)
                 (get-r (dr-reg instr)) (set L-t0)
                 (case (cadr info)
                   [(int16)
                    (get L-t0) (i32 24) (op #x74) (i32 16) (op #x75)
                    (get L-t0) (i32 #xFF00) (op #x71) (i32 8) (op #x76)
                    (op #x72)]
                   [(uint16)
                    (get L-t0) (i32 #xFF) (op #x71) (i32 8) (op #x74)
                    (get L-t0) (i32 #xFF00) (op #x71) (i32 8) (op #x76)
                    (op #x72)]
                   [else
                    (get L-t0) (i32 24) (op #x74)
                    (get L-t0) (i32 24) (op #x76) (op #x72)
                    (get L-t0) (i32 #xFF0000) (op #x71) (i32 8) (op #x76) (op #x72)
                    (get L-t0) (i32 #xFF00) (op #x71) (i32 8) (op #x74) (op #x72)])
                 (set-r (d-dest instr))
                 #t]
                [(ld)
                 (let ([offset (emit-addr instr (cadddr info))])
                   (mem/a (cadr info) offset)
                   (case (caddr info)
                     [(i) (set-r (d-dest instr))]
                     [(d) (set-f (d-dest instr))]
                     [(s) (op #xBB) (set-f (d-dest instr))]))
                 #t]
                [(st)
                 (let ([offset (emit-addr instr (cadddr info))])
                   (case (caddr info)
                     [(i) (get-r (d-dest instr))]
                     [(d) (get-f (d-dest instr))]
                     [(s) (get-f (d-dest instr)) (op #xB6)])
                   (mem/a (cadr info) offset))
                 #t]
                [(b-reg)
                 (set! nonlocal-exit? (eq? (known-jump-target k) 'other))
                 (set! direct-literal (direct-jump-literal k))
                 (case (cadr info)
                   [(always) (get-r (dr-reg instr)) (emit-exit) #f]
                   [else
                    (emit-flag-test (cadr info))
                    (emit-if-then (lambda () (get-r (dr-reg instr)) (emit-exit)))
                    #t])]
                [(b*)
                 (get-r (d-dest instr))
                 (if (eq? (cadr info) 'reg)
                     (begin (get-r (dr-reg instr)) (op #x6A) (mem #x28 0))
                     (let ([imm (di-imm instr)])
                       (if (fx>= imm 0)
                           (mem #x28 imm)
                           (begin (i32 imm) (op #x6A) (mem #x28 0)))))
                 (emit-exit)
                 #f]
                [(adr)
                 (get L-base) (i32 (new-off (fx+ off instr-bytes (fx* instr-bytes (adr-imm instr))))) (op #x6A)
                 (set-r (d-dest instr))
                 #t]
                [(call)
                 (emit-call instr)
                 #t]
                [(return)
                 (emit-c-return)
                 #f]
                [(interp)
                 (emit-helper-call '(void uptr uptr) helper-interp
                                   (lambda () (get-r 0) (get-r (d-dest instr))))
                 #t]
                [(stack-call)
                 (let ([types (stack-call-types k (dr-reg instr))])
                   (if types
                       (emit-ffi-call instr types)
                       (emit-helper-call '(void uptr uptr uptr) helper-ffi-call
                                         (lambda ()
                                           (get-r (dr-reg instr)) (get-r (d-dest instr))
                                           (get L-ms) (i32 call-arena-offset) (op #x6A)))))
                 #t]
                [(inc)
                 (cond
                   [threaded?
                    (get-r (d-dest instr)) (set L-t0)
                    (if (eq? (cadr info) 'reg) (get-r (dr-reg instr)) (i32 (di-imm instr)))
                    (set L-t1)
                    (get L-t0) (get L-t1) (atomic #x1E) ; i32.atomic.rmw.add, produces old value
                    (get L-t1) (op #x6A) (op #x45) (set L-flag)]
                   [else
                    (get-r (d-dest instr)) (set L-t0)
                    (get L-t0)
                    (get L-t0) (mem #x28 0)
                    (if (eq? (cadr info) 'reg) (get-r (dr-reg instr)) (i32 (di-imm instr)))
                    (op #x6A) (set L-t1)
                    (get L-t1) (mem #x36 0)
                    (get L-t1) (op #x45) (set L-flag)])
                 #t]
                [(lock)
                 (cond
                   [threaded?
                    (get-r (d-dest instr))
                    (i32 0) (i32 1) (atomic #x48) ; i32.atomic.rmw.cmpxchg, produces old value
                    (op #x45) (set L-flag)]
                   [else
                    (get-r (d-dest instr)) (set L-t0)
                    (get L-t0) (mem #x28 0) (op #x45) (set L-flag)
                    (get L-flag)
                    (op #x04) (op #x40)
                    (get L-t0) (i32 1) (mem #x36 0)
                    (op #x0B)])
                 #t]
                [(cas)
                 (cond
                   [threaded?
                    (get-r (d-dest instr))
                    (get-r (drr-reg1 instr)) (get-r (drr-reg2 instr)) (atomic #x48)
                    (get-r (drr-reg1 instr)) (op #x46) (set L-flag)]
                   [else
                    (get-r (d-dest instr)) (set L-t0)
                    (get L-t0) (mem #x28 0) (get-r (drr-reg1 instr)) (op #x46) (set L-flag)
                    (get L-flag)
                    (op #x04) (op #x40)
                    (get L-t0) (get-r (drr-reg2 instr)) (mem #x36 0)
                    (op #x0B)])
                 #t]
                [(fence)
                 (when threaded? (op #xFE) (uleb o 3) (op 0)) ; atomic.fence
                 #t]
                [(arena)
                 (let ([imm (fx+ call-arena-offset (di-imm instr))] [d (d-dest instr)])
                   (case (cadr info)
                     [(in)
                      (get L-ms)
                      (if (eq? (caddr info) 'i) (begin (get-r d) (mem #x36 imm)) (begin (get-f d) (mem/a #x39 imm)))]
                     [(out)
                      (get L-ms)
                      (if (eq? (caddr info) 'i) (begin (mem #x28 imm) (set-r d)) (begin (mem/a #x2B imm) (set-f d)))]))
                 #t]
                [else (sorry! 'wasm32 "unhandled kind ~s" (car info))])))
          ;; ---- structured control flow ----
          (define (emit-branch v cond?) ; from the current node
            (ev! (list 'goto v cond?))
            (cond
              [(hashtable-ref forced v #f)
               (i32 (hashtable-ref dispatch-index v #f)) (set L-pc)
               (br (cons 'loop root))]
              [(fx<= (vector-ref rpo v) (vector-ref rpo cur)) (br (cons 'loop v))]
              [(member (cons 'block v) ctx) (br (cons 'block v))]
              [else
               (unless (eqv? (vector-ref idom v) cur)
                 (sorry! 'wasm32 "cannot place node ~s" v))
               (let ([c cur] [e extra])
                 (do-tree v)
                 (set! cur c)
                 (set! extra e))]))
          (define (emit-arm a cond?)
            (cond
              [(fixnum? a) (emit-branch a cond?)]
              [a
               ;; in another piece
               (set! live-mask -1)
               (emit-exit-at (cadr a))]
              [else (op #x00)]))
          (define (emit-node x)
            (set! cur x)
            (set! extra 0)
            (set! live-mask -1)
            (cond
              [(fx= x root)
               (cond
                 [root-dispatches?
                  (get (if (vector-ref loop-header root) L-pc L-sub))
                  (let ([targets (append (iota n-entries) dispatch)])
                    (op #x0E) (uleb o (length targets))
                    (for-each (lambda (t) (uleb o (depth-of (cons 'block t)))) targets)
                    (uleb o (depth-of (cons 'block 0))))]
                 [else (emit-branch 0 #f)])]
              [(fx< x n-entries)
               ;; entry stub; the context's copies of parameter registers
               ;; are stale, as if they were modified here
               (ev! (cons 'def param-mask))
               (emit-load-regs (load-set x))
               (get L-ip) (i32 (new-off (list-ref entries x))) (op #x6B) (set L-base)
               (emit-branch (car (vector-ref node-arms x)) #f)]
              [else
               (let* ([j (vector-ref node-block x)] [term (vector-ref block-term j)] [arms (vector-ref node-arms x)])
                 (do ([k (vector-ref block-start j) (fx+ k 1)]) ((fx= k (vector-ref block-end j)))
                   (emit-instr k))
                 (case (car term)
                   [(goto) (emit-arm (car arms) #f)]
                   [(cond)
                    (emit-flag-test (cadr term))
                    (op #x04) (op #x40) (push! 'if)
                    (set! extra (fx+ extra 1))
                    (emit-arm (car arms) #t)
                    (set! extra (fx- extra 1))
                    (op #x05)
                    (emit-arm (cadr arms) #f)
                    (pop!) (op #x0B)]
                   [else (when (cadr term) (op #x00))]))]))
          (define (do-tree x)
            (cond
              [(vector-ref loop-header x)
               (op #x03) (op #x40) (push! (cons 'loop x))
               (node-within x (vector-ref block-children x))
               (pop!) (op #x0B)]
              [else (node-within x (vector-ref block-children x))]))
          (define (node-within x ys)
            (cond
              [(null? ys) (emit-node x)]
              [else
               (op #x02) (op #x40) (push! (cons 'block (car ys)))
               (node-within x (cdr ys))
               (pop!) (op #x0B)
               (do-tree (car ys))]))
          ;; ---- function body ----
          (when root-dispatches?
            (get L-ip) (mem #x28 0) (i32 slot-entries) (op #x71) (set L-sub))
          (when (vector-ref loop-header root) (get L-sub) (set L-pc))
          (do-tree root)
          (op #x00) ; unreachable
          (op #x0B)
          (and (not an) (cons events site)))

        (define (analyze events n-sites)
          ;; `events` has, for each target, events in reverse order
          (let ([fwd (vector-map reverse events)]
                [modin (make-vector n-nodes 0)]
                [livein (make-vector n-nodes 0)]
                [stores (make-vector n-sites 0)]
                [reloads (make-vector n-sites 0)])
            ;; forward: registers possibly modified since entry, which must
            ;; be stored at an exit or before a C call
            (let loop ()
              (let ([changed? #f])
                (do ([t 0 (fx+ t 1)]) ((fx= t n-nodes))
                  (let ev-loop ([es (vector-ref fwd t)] [mod (vector-ref modin t)])
                    (unless (null? es)
                      (let ([e (car es)])
                        (case (car e)
                          [(use) (ev-loop (cdr es) mod)]
                          [(def) (ev-loop (cdr es) (bitwise-ior mod (cdr e)))]
                          [(exit)
                           ;; store modified registers that may be live at the target
                           (let ([s (cadr e)])
                             (vector-set! stores s (bitwise-ior (bitwise-and mod (cadddr e) (bitwise-not param-mask))
                                                                (vector-ref stores s))))
                           (ev-loop (cdr es) mod)]
                          [(return)
                           (let ([s (cadr e)])
                             (vector-set! stores s (bitwise-ior mod (vector-ref stores s))))
                           (ev-loop (cdr es) mod)]
                          [(call)
                           (let ([s (cadr e)]) (vector-set! stores s (bitwise-ior mod (vector-ref stores s))))
                           (ev-loop (cdr es) 0)]
                          [(goto)
                           (let* ([j (cadr e)] [old (vector-ref modin j)] [new (bitwise-ior old mod)])
                             (unless (= old new) (vector-set! modin j new) (set! changed? #t)))
                           (ev-loop (cdr es) mod)]
                          [(goto-entries)
                           (for-each (lambda (j)
                                       (let* ([old (vector-ref modin j)] [new (bitwise-ior old (bitwise-and mod (cadr e)))])
                                         (unless (= old new) (vector-set! modin j new) (set! changed? #t))))
                                     local-targets)
                           (ev-loop (cdr es) mod)])))))
                (when changed? (loop))))
            ;; backward: registers whose values are needed, which must be
            ;; loaded at an entry or reloaded after a C call
            (let loop ()
              (let ([changed? #f])
                (do ([t (fx- n-nodes 1) (fx- t 1)]) ((fx< t 0))
                  (let ([live (fold-left
                               (lambda (live e)
                                 (case (car e)
                                   [(use) (bitwise-ior live (cdr e))]
                                   [(def) (bitwise-and live (bitwise-not (cdr e)))]
                                   [(exit)
                                    ;; parameter registers are passed even if unmodified
                                    (let ([st (bitwise-ior (vector-ref stores (cadr e))
                                                           (bitwise-and (cadddr e) param-mask))])
                                      (if (caddr e) (bitwise-ior live st) st))]
                                   [(return) (let ([st (vector-ref stores (cadr e))]) (if (caddr e) (bitwise-ior live st) st))]
                                   [(goto) (let ([li (vector-ref livein (cadr e))]) (if (caddr e) (bitwise-ior live li) li))]
                                   [(goto-entries)
                                    (bitwise-ior live
                                                 (bitwise-and (cadr e)
                                                              (fold-left (lambda (li j) (bitwise-ior li (vector-ref livein j))) 0 local-targets)))]
                                   [(call) (vector-set! reloads (cadr e) live) (vector-ref stores (cadr e))]))
                               0
                               (vector-ref events t))])
                    (unless (= live (vector-ref livein t))
                      (vector-set! livein t live)
                      (set! changed? #t))))
                (when changed? (loop))))
            (list stores reloads livein)))

        ;; Two passes: record and analyze, then emit
        (let* ([rec (let-values ([(o get) (open-bytevector-output-port)]) (emit-body o #f))]
               [an (analyze (car rec) (cdr rec))])
          (let-values ([(o get) (open-bytevector-output-port)])
            ;; locals: i32 temporaries and registers, an i64 temporary,
            ;; and f64 registers and temporary
            (uleb o 3)
            (uleb o (fx- L-i64 L-sub)) (put-u8 o I32)
            (uleb o 1) (put-u8 o I64)
            (uleb o (fx+ n-fpregs 1)) (put-u8 o F64)
            (emit-body o an)
            (get))))

      ;; Entries that a transfer within the function might reach: the
      ;; start of a procedure that refers to itself by name, and, if the
      ;; code might call itself, return points of calls that might go to
      ;; the same code object
      (define (call-kind off) ; for the call before a return point
        (let ([k (hashtable-ref off->k off #f)])
          (cond
            [(fx= k 0) #f]
            [(fx= (item-end (fx- k 1)) off) #f] ; not after an rp header
            [else
             (let ([info (op-info (item-instr (fx- k 1)))])
               (case (car info)
                 [(b-imm) 'self] ; call to a label in this code
                 [(b-reg) (let ([t (known-jump-target (fx- k 1))])
                            (cond
                              [(fixnum? t) 'self]
                              [(eq? t 'other) #f]
                              [else 'unknown]))]
                 [(b*) 'unknown]
                 [else #f]))])))
      (define self-call?
        (or named-self-ref?
            (ormap (lambda (off) (eq? (call-kind off) 'self)) entries)))
      (define (maybe-local-entry? off)
        (and self-call?
             (if (fx= off 0)
                 named-self-ref?
                 (and (call-kind off) #t))))
      (define pieces
        (let loop ([p 0])
          (if (fx= p n-pieces)
              '()
              (let*-values ([(es) (vector-ref piece-entries p)]
                            [(local-es other-es) (if (fx= n-pieces 1)
                                                     (partition maybe-local-entry? es)
                                                     (values '() es))]
                            [(local-es other-es) (if (fx<= (length local-es) max-local-entries)
                                                     (values local-es other-es)
                                                     (values '() es))])
                (let ([es (append local-es other-es)])
                  (set! current-piece p)
                  (cons (cons (map new-off es) (translate-piece (vector-ref starts p) (piece-end p) es (length local-es)))
                        (loop (fx+ p 1))))))))
      (values pieces (lambda (off) (hashtable-ref new-offs off #f)) new-code-list new-size))

    ;; The words of each rp header, as a list of (entry-offset word ...)
    (define (rp-headers size code-list toplinks bv)
      (let ([ht (make-eqv-hashtable)]) ; offset -> code-list word
        (let loop ([c* code-list] [a 0])
          (unless (null? c*)
            (let ([c (car c*)])
              (case (car c)
                [(byte) (loop (cdr c*) (fx+ a 1))]
                [(word) (loop (cdr c*) (fx+ a 2))]
                [(long code-top-link abs) (hashtable-set! ht a c) (loop (cdr c*) (fx+ a 4))]
                [(quad) (loop (cdr c*) (fx+ a 8))]
                [else (loop (cdr c*) a)]))))
        (map (lambda (p)
               (let ([end (fx+ p (fx* 2 ptr-bytes))]
                     [start (if (fx= 1 (fxand 1 (bytevector-u8-ref bv (fx+ p ptr-bytes))))
                                p
                                (fx- p (fx* 2 ptr-bytes)))])
                 (cons end
                       (let loop ([a start])
                         (if (fx= a end) '() (cons (hashtable-ref ht a #f) (loop (fx+ a ptr-bytes))))))))
             toplinks)))

    ;; ------------------------------------------------------------
    ;; Attaching Wasm to code records

    ;; The extra function types and direct calls of a code object, as
    ;; bytes: the number of types, the number of sites, the number of
    ;; direct calls, each site as a content offset and type index, each
    ;; direct call as the content offset of the function index to patch
    ;; and of the literal word for the target, the byte length of the encoded types, the encoded
    ;; types padded to a multiple of 4 bytes, and a callable's stub (see
    ;; `callable-stub`); or empty if there are no extra types, no direct
    ;; calls, and no stub
    (define (extra-types-area body-lens content-offset stub)
      (if (and (null? extra-types) (null? direct-calls) (not stub))
          '()
          (let* ([body-offsets (let loop ([lens body-lens] [off content-offset])
                                 (if (null? lens) '() (cons off (loop (cdr lens) (fx+ off (car lens))))))]
                 [type-bytes (apply append (reverse extra-types))]
                 [u32 (lambda (n) (list (fxand n #xFF) (fxand (fxsrl n 8) #xFF)
                                        (fxand (fxsrl n 16) #xFF) (fxand (fxsrl n 24) #xFF)))])
            (append (u32 (length extra-types))
                    (u32 (length extra-sites))
                    (u32 (length direct-calls))
                    (apply append
                           (map (lambda (site)
                                  (append (u32 (fx+ (list-ref body-offsets (car site)) (cadr site)))
                                          (u32 (cddr site))))
                                (reverse extra-sites)))
                    (apply append
                           (map (lambda (call)
                                  (append (u32 (fx+ (list-ref body-offsets (car call)) (cadr call)))
                                          (u32 (cddr call))))
                                (reverse direct-calls)))
                    (u32 (length type-bytes))
                    type-bytes
                    (pad4 type-bytes)
                    ;; a callable's stub: body length (0 for none), type
                    ;; length, type, and body
                    (if stub
                        (append (u32 (length (cdr stub)))
                                (u32 (length (car stub)))
                                (car stub)
                                (pad4 (car stub))
                                (cdr stub)
                                (pad4 (cdr stub)))
                        (u32 0))))))
    (define (pad4 l) (make-list (fxand (fx- 4 (fxand (length l) 3)) 3) 0))

    (define (code-record-flags c) (list-ref c 2))
    (define (code-record-name c) (list-ref c 4))
    (define (code-record-size c) (list-ref c 6))
    (define (code-record-code-list c) (list-ref c 7))

    (lambda (func*)
      (let ([codes (map (lambda (func) ($c-func-code-record func)) func*)]
            [code-maps (make-eq-hashtable)]     ; code record -> offset map
            [extra-entries (make-eq-hashtable)]) ; code record -> list of offsets
        (let ([images
               (map (lambda (c)
                      (let-values ([(bv toplinks relocs) (code-image (code-record-size c) (code-record-code-list c))])
                        ;; any relocation that refers to code in this unit makes an entry there
                        (for-each (lambda (r)
                                    (let ([n (cadr r)] [x (caddr r)])
                                      (when (and (pair? x) (eq? (car x) 'code)
                                                 (fx>= n (constant code-data-disp)))
                                        (hashtable-update! extra-entries x
                                                           (lambda (l) (cons (fx- n (constant code-data-disp)) l))
                                                           '()))))
                                  relocs)
                        (list bv toplinks
                              (let ([ht (make-eqv-hashtable)])
                                (for-each (lambda (r) (hashtable-set! ht (car r) (cdr r))) relocs)
                                (lambda (off) (hashtable-ref ht off #f)))
                              ;; a reference to a variable with the same name as the
                              ;; code, as in a recursive top-level procedure
                              (let ([name (code-record-name c)])
                                (and (string? name)
                                     (ormap (lambda (r)
                                              (let ([x (caddr r)])
                                                (and (pair? x)
                                                     (eq? (car x) 'object)
                                                     (symbol? (cadr x))
                                                     (string=? (symbol->string (cadr x)) name))))
                                            relocs))))))
                    codes)])
          (for-each
           (lambda (c image)
             (let* ([size (code-record-size c)]
                    [bv (car image)]
                    [toplinks (cadr image)]
                    [lit-target (caddr image)]
                    [self-ref? (cadddr image)]
                    [items (decode bv size toplinks)]
                    [adr-targets (let loop ([k 0] [acc '()])
                                   (if (fx= k (vector-length items))
                                       acc
                                       (let* ([item (vector-ref items k)] [instr (cdr item)])
                                         (loop (fx+ k 1)
                                               (if (and (fx= (instr-op instr) (constant pb-adr))
                                                        (fx> (adr-imm instr) 0))
                                                   (cons (fx+ (car item) instr-bytes (fx* instr-bytes (adr-imm instr))) acc)
                                                   acc)))))]
                    [entries (if (fx= (vector-length items) 0)
                                 '()
                                 (let ([l (append (if (fx= (car (vector-ref items 0)) 0)
                                                      (list 0)  ; code doesn't start with an rp header
                                                      '())
                                              (map (lambda (p) (fx+ p (fx* 2 ptr-bytes))) toplinks)
                                              adr-targets
                                              (filter (lambda (n) (fx< n size))
                                                      (hashtable-ref extra-entries c '())))])
                               (let loop ([l (list-sort fx< l)])
                                 (cond
                                   [(null? l) '()]
                                   [(and (pair? (cdr l)) (fx= (car l) (cadr l))) (loop (cdr l))]
                                   [else (cons (car l) (loop (cdr l)))]))))])
               (set! extra-types '())
               (set! extra-sites '())
               (set! direct-calls '())
               (let*-values ([(pieces code-map new-code-list size)
                              (if (null? entries)
                                  (values '() #f (code-record-code-list c) size)
                                  (translate-code items entries c lit-target self-ref?
                                                  (rp-headers size (code-record-code-list c) toplinks bv)))])
                 (when code-map (hashtable-set! code-maps c code-map))
                 (let* ([bodies (map cdr pieces)]
                        [body-len (apply fx+ (map bytevector-length bodies))]
                        [pad (fxand (fx- 4 (fxand body-len 3)) 3)]
                        [stub (let ([types (callable-types c items lit-target)])
                                (and types
                                     (let-values ([(type body) (callable-stub types)])
                                       (cons type body))))]
                        [types-area (extra-types-area (map bytevector-length bodies) size stub)]
                        [types-len (length types-area)]
                        [all-entries (apply append (map car pieces))]
                        [n (length all-entries)]
                        [m (length pieces)]
                        [extra (append
                                (apply append
                                       (map (lambda (body) (map (lambda (b) (cons 'byte b)) (bytevector->u8-list body)))
                                            bodies))
                                (make-list pad '(byte . 0))
                                (map (lambda (b) (cons 'byte b)) types-area)
                                (map (lambda (e) (cons 'long e)) all-entries)
                                ;; per piece: body offset, body length, entry count
                                (let loop ([pieces pieces] [offset size])
                                  (if (null? pieces)
                                      '()
                                      (let ([len (bytevector-length (cdar pieces))])
                                        (cons* (cons 'long offset)
                                               (cons 'long len)
                                               (cons 'long (length (caar pieces)))
                                               (loop (cdr pieces) (fx+ offset len))))))
                                (list (cons 'long (if (fx= types-len 0) 0 (fx+ size body-len pad)))
                                      (cons 'long m)
                                      (cons 'long n)
                                      (cons 'long magic)
                                      (cons 'long 0)))])       ; set when installed
                   (set-car! (list-tail c 7) (append new-code-list extra))
                   (set-car! (list-tail c 6) (fx+ size body-len pad types-len (fx* 4 n) (fx* 12 m) 20))))))
           codes images)
          ;; Now that all layouts are known, adjust references to code
          (for-each
           (lambda (c)
             (define (adjust n x)
               (let ([m (and (pair? x) (eq? (car x) 'code) (hashtable-ref code-maps x #f))])
                 (if (and m (fx>= n (constant code-data-disp)))
                     (fx+ (or (m (fx- n (constant code-data-disp)))
                              (sorry! 'wasm32 "no new offset for reference ~s" n))
                          (constant code-data-disp))
                     n)))
             (set-car! (list-tail c 7)
                       (map (lambda (i)
                              (record-case i
                                [(abs pb-abs) (n x) (list (car i) (adjust n x) x)]
                                [else i]))
                            (code-record-code-list c)))
             (let ([info (list-ref c 8)] [m (hashtable-ref code-maps c #f)])
               (include "types.ss")
               (when (and m (code-info? info) (code-info-rpis info))
                 (let ([v (code-info-rpis info)])
                   (do ([i 0 (fx+ i 1)]) ((fx= i (vector-length v)))
                     (let* ([r (vector-ref v i)]
                            [o (m (fx- (rp-info-offset r) (constant code-data-disp)))])
                       (unless o (sorry! 'wasm32 "no new offset for return point"))
                       (vector-set! v i (make-rp-info (fx+ o (constant code-data-disp))
                                                      (rp-info-src r) (rp-info-sexpr r) (rp-info-mask r)))))))))
           codes))))))
