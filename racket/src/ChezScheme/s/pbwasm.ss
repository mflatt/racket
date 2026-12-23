;; pbwasm.ss
;; Run-time translation of pb code objects to WebAssembly, for a pb32
;; build running on Emscripten (non-threaded).
;;
;; Each translated code object becomes one Wasm function that has the
;; same protocol as a pbchunk C function: it receives the machine
;; state, the address of the `pb-chunk` instruction that was used to
;; enter it, and a sub-index for the entry point; it returns the
;; address where the interpreter should continue. The first
;; instruction at each entry point is replaced by a `pb-chunk`
;; instruction. Entry points are the start of the code, return points
;; (after an rp header), and instructions after one that the
;; translation leaves to the interpreter.
;;
;; Within a function, pb registers are kept in Wasm locals. A
;; dataflow analysis determines which registers to load at each entry
;; point, which to store at each exit, and which to reload after a
;; call to C. Branches within the code object become Wasm branches: a
;; forward branch is a `br` out of a nested block, and a backward
;; branch goes through a `br_table` dispatch in a loop. (Relooping
;; with Ramsey's algorithm was tried and measured as about the same
;; speed overall.) Calls to C functions (`pb-call`) use
;; `call_indirect`, since a C function pointer is an index into the
;; function table. Instructions that are not supported end the chunk,
;; returning to the interpreter.
;;
;; The `enable-pbwasm` parameter (defined in "back.ss") selects when
;; code is translated:
;;
;;  * `always`: code is translated when it is created by `compile` or
;;    loaded by `fasl-read`; the kernel records new code objects
;;    between `$pbwasm-start!` and `$pbwasm-pending!`, which the
;;    compiler and `fasl-read` call.
;;
;;  * `demand`: code is translated after it has been called enough
;;    times; the compiler (when the parameter is not #f) starts each
;;    code object with a `pb-count` instruction, the interpreter
;;    counts in the instruction, and when the count reaches a
;;    threshold, the kernel reports the code object through an event,
;;    so that the event handler calls `$pbwasm-hot!`.
;;
;;  * #f: no translation, and the compiler does not emit `pb-count`.
;;
;; Other system-level functions:
;;
;;   ($pbwasm-supported?)       ; => #t if the kernel supports translation
;;   ($pbwasm-translate! p [static?]) ; translate code reachable from `p`
;;   ($pbwasm-stats)            ; => association list
;;   ($pbwasm-dump! prefix)     ; for debugging: write modules to files
;;
;; Limitation: the 16-bit chunk index in a `pb-chunk` instruction
;; limits a process to 65536 chunks in total, including chunks in the
;; boot files, and chunk indices and table entries are not reclaimed
;; when code objects are collected. When indices run out, translation
;; stops.

(let ()
  ;; definitions for configurations that do not support translation;
  ;; the definitions below replace these for pb32
  (define (unsupported who) ($oops who "not supported for this machine configuration"))
  (set! $pbwasm-supported? (lambda () #f))
  (set! $pbwasm-hot-pending #f)
  (set! $pbwasm-start! (lambda () (void)))
  (set! $pbwasm-pending! (lambda () 0))
  (set! $pbwasm-hot! (lambda () 0))
  (set-who! $pbwasm-translate!
    (case-lambda
     [(x) (unsupported who)]
     [(x static?) (unsupported who)]))
  (set! $pbwasm-stats (lambda () '()))
  (set-who! $pbwasm-dump! (lambda (prefix) (unsupported who))))

(constant-case architecture
 [(pb)
  (constant-case ptr-bits
   [(32)
(let ()

(define instr-bytes 4)
(define ptr-bytes (constant ptr-bytes))
(define max-entries 256)

(define regs-offset 0)
(define fpregs-offset (fx- (constant tc-pb-fpregs-disp) (constant tc-pb-regs-disp)))
(define call-arena-offset (fx- (constant tc-pb-call-arena-disp) (constant tc-pb-regs-disp)))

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

(define (put-name o s)
  (let ([bv (string->utf8 s)])
    (uleb o (bytevector-length bv))
    (put-bytevector o bv)))

(define (put-section o id bv)
  (put-u8 o id)
  (uleb o (bytevector-length bv))
  (put-bytevector o bv))

(define (call-with-bytevector-output proc)
  (let-values ([(o get) (open-bytevector-output-port)])
    (proc o)
    (get)))

(define I32 #x7F)
(define I64 #x7E)
(define F64 #x7C)

;; ------------------------------------------------------------
;; Instruction decoding

;; An instruction is represented as a signed 32-bit integer, which
;; is not necessarily a fixnum
(define (instr-op instr) (bitwise-and instr #xFF))
(define (d-dest instr) (bitwise-and (bitwise-arithmetic-shift-right instr 8) #xF))
(define (dr-reg instr) (bitwise-and (bitwise-arithmetic-shift-right instr 16) #xF))
(define (di-imm instr) (bitwise-arithmetic-shift-right instr 16)) ; signed
(define (di-imm/u instr) (bitwise-and (bitwise-arithmetic-shift-right instr 16) #xFFFF))
(define (adr-imm instr) (bitwise-arithmetic-shift-right instr 12))
(define (drr-reg1 instr) (bitwise-and (bitwise-arithmetic-shift-right instr 12) #xF))
(define (drr-reg2 instr) (bitwise-and (bitwise-arithmetic-shift-right instr 16) #xF))
(define (i-imm instr) (bitwise-arithmetic-shift-right instr 8))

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
  [pb-nop nop]
  [pb-count nop]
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
  [pb-fence-pb-fence-store-store nop]
  [pb-fence-pb-fence-acquire nop]
  [pb-fence-pb-fence-release nop]
  [pb-call-arena-in arena in i]
  [pb-fp-call-arena-in arena in d]
  [pb-call-arena-out arena out i]
  [pb-fp-call-arena-out arena out d])

;; anything not in the table (including `pb-return`, `pb-interp`,
;; `pb-inc`, `pb-lock`, `pb-cas`, `pb-rev-op`, `pb-stack-call`, and
;; `pb-chunk`) is left to the interpreter

(define (op-info instr) (vector-ref op-table (instr-op instr)))

(define (sets-flag? instr)
  (let ([info (op-info instr)])
    (if info
        (memq (car info) '(sigop cmp fpcmp))
        ;; unsupported: inc, lock, and cas set the flag
        (let ([op (instr-op instr)])
          (or (fx= op (constant pb-inc-pb-register))
              (fx= op (constant pb-inc-pb-immediate))
              (fx= op (constant pb-lock))
              (fx= op (constant pb-cas)))))))

(define (supported? instr) (and (op-info instr) #t))

;; unconditional transfer: code after is not reached by falling through
(define (ends-flow? instr)
  (let ([info (op-info instr)])
    (and info
         (case (car info)
           [(b-reg b-imm) (eq? (cadr info) 'always)]
           [(b*) #t]
           [else #f]))))

(define prototypes (constant pb-prototype-table))

(define (prototype-for index)
  (or (ormap (lambda (p) (and (eqv? (cdr p) index) (car p))) prototypes)
      ($oops 'pbwasm "unknown prototype ~s" index)))

;; ------------------------------------------------------------
;; Reading a code object

(define (code-length c) ($object-ref 'iptr c (constant code-length-disp)))
(define (code-u32 c i) ($object-ref 'integer-32 c (fx+ (constant code-data-disp) i)))
(define (code-u8 c i) ($object-ref 'unsigned-8 c (fx+ (constant code-data-disp) i)))

;; Returns a vector of items, where each item is an offset with an
;; instruction or #f for data, plus a list of return-point offsets.
(define (decode c)
  (let ([len (code-length c)])
    (let loop ([i 0] [headers '()] [items '()] [rps '()])
      (cond
        [(fx>= i len) (values (list->vector (reverse items)) (reverse rps))]
        [(and (pair? headers) (fx= i (caar headers)))
         (let ([after (fx+ i (cdar headers))])
           (loop after (cdr headers) items (cons after rps)))]
        [else
         (let ([instr (code-u32 c i)])
           (define (insert header)
             (let ins ([headers headers])
               (cond
                 [(null? headers) (list header)]
                 [(fx<= (car header) (caar headers)) (cons header headers)]
                 [else (cons (car headers) (ins (cdr headers)))])))
           (cond
             [(fx= (instr-op instr) (constant pb-literal))
              (loop (fx+ i instr-bytes ptr-bytes) headers (cons (cons i instr) items) rps)]
             [(and (fx= (instr-op instr) (constant pb-adr))
                   (fx> (adr-imm instr) 0))
              ;; an `adr` with a forward offset refers to a return
              ;; point, which is preceded by an rp header
              (let* ([after (fx+ i instr-bytes (fx* instr-bytes (adr-imm instr)))]
                     [size (if (fx= 1 (fxand 1 (code-u8 c (fx- after ptr-bytes))))
                               (constant size-rp-compact-header)
                               (constant size-rp-header))])
                (loop (fx+ i instr-bytes) (insert (cons (fx- after size) size))
                      (cons (cons i instr) items) rps))]
             [else
              (loop (fx+ i instr-bytes) headers (cons (cons i instr) items) rps)]))]))))

(define (already-chunked? items)
  (let loop ([k 0])
    (and (fx< k (vector-length items))
         (or (fx= (instr-op (cdr (vector-ref items k))) (constant pb-chunk))
             (loop (fx+ k 1))))))

;; ------------------------------------------------------------
;; Translating one code object

;; local-variable indices
(define L-ms 0)
(define L-ip 1)
(define L-sub 2)
(define L-flag 3)
(define L-base 4)
(define L-pc 5)
(define L-ret 6)
(define L-t0 7)
(define L-t1 8)
(define L-t2 9)
(define L-r0 10)  ; 16 i32 registers
(define L-i64 26)
(define L-f0 27)  ; 8 f64 registers
(define L-ftmp 35)
(define (R k) (fx+ L-r0 k))
(define (F k) (fx+ L-f0 k))

;; Returns a bytevector for the function body and a list of entry
;; offsets in sub-index order, or #f if there's nothing worth translating.
;; `type-index` maps a prototype to a Wasm type index.
(define (translate-code c type-index)
  (let-values ([(items rps) (decode c)])
    (cond
      [(fx= 0 (vector-length items)) #f]
      [(already-chunked? items) #f]
      [else (translate-items items rps type-index)])))

(define (translate-items items rps type-index)
  (define n (vector-length items))
  (define (item-off k) (car (vector-ref items k)))
  (define (item-instr k) (cdr (vector-ref items k)))
  ;; offset -> item index
  (define off->k
    (let ([ht (make-eqv-hashtable)])
      (do ([k 0 (fx+ k 1)]) ((fx= k n) ht) (hashtable-set! ht (item-off k) k))))
  (define (instr-at off) (let ([k (hashtable-ref off->k off #f)]) (and k (item-instr k))))
  (define (after-flag-setter? k)
    (and (fx> k 0)
         (fx= (fx+ (item-off (fx- k 1)) (if (fx= (instr-op (item-instr (fx- k 1))) (constant pb-literal))
                                            (fx+ instr-bytes ptr-bytes)
                                            instr-bytes))
              (item-off k))
         (sets-flag? (item-instr (fx- k 1)))))
  (define (entry-ok? off)
    (let ([k (hashtable-ref off->k off #f)])
      (and k
           (supported? (item-instr k))
           (not (after-flag-setter? k)))))
  ;; entry points: start, return points, then instructions after an
  ;; unsupported instruction or an unconditional jump
  (define entries
    (let* ([primary (filter entry-ok? (cons 0 rps))]
           [secondary (let loop ([k 0] [acc '()])
                        (cond
                          [(fx= k (fx- n 1)) (reverse acc)]
                          [else
                           (let ([instr (item-instr k)] [next (item-off (fx+ k 1))])
                             (loop (fx+ k 1)
                                   (if (and (or (not (supported? instr)) (ends-flow? instr))
                                            (entry-ok? next)
                                            (not (memv next primary)))
                                       (cons next acc)
                                       acc)))]))]
           [all (append primary secondary)])
      (if (fx> (length all) max-entries)
          (list-head all max-entries)
          all)))
  ;; block leaders: entries plus targets of immediate branches
  (define leaders
    (let ([ht (make-eqv-hashtable)])
      (for-each (lambda (off) (hashtable-set! ht off #t)) entries)
      (do ([k 0 (fx+ k 1)]) ((fx= k n))
        (let* ([instr (item-instr k)] [info (op-info instr)])
          (when (and info (eq? (car info) 'b-imm))
            (let ([target (fx+ (item-off k) instr-bytes (i-imm instr))])
              (when (and (instr-at target) (supported? (instr-at target)))
                (hashtable-set! ht target #t))))))
      (let ([v (hashtable-keys ht)])
        (vector-sort! fx< v)
        v)))
  (define n-entries (length entries))
  (define n-blocks (vector-length leaders))
  (define n-targets (fx+ n-entries n-blocks))
  (define leader->block
    (let ([ht (make-eqv-hashtable)])
      (do ([j 0 (fx+ j 1)]) ((fx= j n-blocks) ht) (hashtable-set! ht (vector-ref leaders j) j))))

  ;; Register sets are bitmasks: bits 0-15 for registers and bits
  ;; 16-23 for fp registers. The body is emitted twice: the first time
  ;; (`an` is #f) records register uses, definitions, and control
  ;; transfers per target; `analyze` turns that into the register sets
  ;; to load at each entry, store at each exit, and reload after each C
  ;; call, which the second emission uses.
  (define (emit-body o an)
    (define cur 0)    ; current target index in the dispatch nesting
    (define extra 0)  ; additional nesting depth (e.g., `if`)
    (define site 0)   ; counter for exits and calls
    (define events (make-vector n-targets '())) ; per target, most recent first
    (define (ev! e) (unless an (vector-set! events cur (cons e (vector-ref events cur)))))
    (define (next-site!) (let ([s site]) (set! site (fx+ s 1)) s))
    (define (store-set s) (if an (vector-ref (car an) s) 0))
    (define (reload-set s) (if an (vector-ref (cadr an) s) 0))
    (define (load-set t) (if an (vector-ref (caddr an) t) 0))
    (define (op b) (put-u8 o b))
    (define (get l) (op #x20) (uleb o l))
    (define (set l) (op #x21) (uleb o l))
    (define (i32 n) (op #x41) (sleb o (s32 n)))
    (define (mem opcode offset) (op opcode) (uleb o 0) (uleb o offset))
    (define (get-r k) (ev! (cons 'use (fxsll 1 k))) (get (R k)))
    (define (set-r k) (ev! (cons 'def (fxsll 1 k))) (set (R k)))
    (define (get-f k) (ev! (cons 'use (fxsll 1 (fx+ 16 k)))) (get (F k)))
    (define (set-f k) (ev! (cons 'def (fxsll 1 (fx+ 16 k)))) (set (F k)))
    (define (br-depth target) (fx+ extra (fx- target cur 1)))
    (define (loop-depth) (fx+ extra (fx- n-targets cur 1)))
    (define (emit-exit) ; value on stack
      (let ([s (next-site!)])
        (ev! (list 'exit s (fx> extra 0)))
        (set L-ret)
        (emit-store-regs (store-set s))
        (get L-ret)
        (op #x0F)))
    (define (emit-exit-at off)
      (get L-base) (i32 off) (op #x6A)
      (emit-exit))
    (define (emit-goto off) ; off is a leader
      (let ([target (fx+ n-entries (hashtable-ref leader->block off #f))])
        (ev! (list 'goto target (fx> extra 0)))
        (cond
          [(fx> target cur)
           (op #x0C) (uleb o (br-depth target))]
          [else
           (i32 target) (set L-pc)
           (op #x0C) (uleb o (loop-depth))])))
    (define (emit-if-then thunk) ; condition on stack
      (op #x04) (op #x40)
      (set! extra (fx+ extra 1))
      (thunk)
      (set! extra (fx- extra 1))
      (op #x0B))
    (define (in-set? mask k) (not (fx= 0 (fxand mask (fxsll 1 k)))))
    (define (emit-store-regs mask)
      (do ([k 0 (fx+ k 1)]) ((fx= k 16))
        (when (in-set? mask k)
          (get L-ms) (get (R k)) (mem #x36 (fx+ regs-offset (fx* k 4)))))
      (do ([k 0 (fx+ k 1)]) ((fx= k 8))
        (when (in-set? mask (fx+ 16 k))
          (get L-ms) (get (F k)) (mem #x39 (fx+ fpregs-offset (fx* k 8))))))
    (define (emit-load-regs mask)
      (do ([k 0 (fx+ k 1)]) ((fx= k 16))
        (when (in-set? mask k)
          (get L-ms) (mem #x28 (fx+ regs-offset (fx* k 4))) (set (R k))))
      (do ([k 0 (fx+ k 1)]) ((fx= k 8))
        (when (in-set? mask (fx+ 16 k))
          (get L-ms) (mem #x2B (fx+ fpregs-offset (fx* k 8))) (set (F k)))))
    (define (emit-flag-test kind) ; leaves condition on stack
      (case kind
        [(fals) (get L-flag) (op #x45)]
        [(true) (get L-flag)]
        [else ($oops 'pbwasm "bad branch kind")]))
    (define (emit-addr instr kind) ; address for ld/st
      (case kind
        [(reg) (get-r (drr-reg1 instr)) (get-r (drr-reg2 instr)) (op #x6A) 0]
        [else
         (let ([imm (di-imm instr)])
           (get-r (drr-reg1 instr))
           (cond
             [(fx>= imm 0) imm]
             [else (i32 imm) (op #x6A) 0]))]))
    (define (emit-call instr)
      (let* ([proto (prototype-for (di-imm instr))]
             [proc-reg (d-dest instr)]
             [s (next-site!)])
        ;; sync registers to the machine state, since C code can access them
        (emit-store-regs (store-set s))
        (let loop ([args (cdr proto)] [int 0] [fp 0])
          (unless (null? args)
            (case (car args)
              [(double) (get-f (fx+ 1 fp)) (loop (cdr args) int (fx+ fp 1))]
              [(int64)
               (get-r (fx+ 9 int)) (op #xAD)
               (get-r (fx+ 9 int 1)) (op #xAD) (op #x42) (sleb o 32) (op #x86)
               (op #x84)
               (loop (cdr args) (fx+ int 2) fp)]
              [else (get-r (fx+ 9 int)) (loop (cdr args) (fx+ int 1) fp)])))
        (get-r proc-reg)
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
    (define (emit-instr k)
      ;; returns #t if control can fall through
      (let* ([off (item-off k)] [instr (item-instr k)] [info (op-info instr)])
        (case (car info)
          [(nop) #t]
          [(literal)
           (get L-base) (mem #x28 (fx+ off instr-bytes)) (set-r (d-dest instr)) #t]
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
           (if (eq? (caddr info) 'reg) (get-r (drr-reg2 instr)) (i32 (di-imm instr)))
           (op (cadr info))
           (set-r (d-dest instr))
           #t]
          [(sigop)
           (get-r (drr-reg1 instr)) (set L-t0)
           (if (eq? (caddr info) 'reg) (get-r (drr-reg2 instr)) (i32 (di-imm instr)))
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
          [(ld)
           (let ([offset (emit-addr instr (cadddr info))])
             (mem (cadr info) offset)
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
             (mem (cadr info) offset))
           #t]
          [(b-imm)
           (let* ([target (fx+ off instr-bytes (i-imm instr))]
                  [internal? (hashtable-contains? leader->block target)])
             (case (cadr info)
               [(always)
                (if internal? (emit-goto target) (emit-exit-at target))
                #f]
               [else
                (emit-flag-test (cadr info))
                (emit-if-then (lambda () (if internal? (emit-goto target) (emit-exit-at target))))
                #t]))]
          [(b-reg)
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
           (get L-base) (i32 (fx+ off instr-bytes (fx* instr-bytes (adr-imm instr)))) (op #x6A)
           (set-r (d-dest instr))
           #t]
          [(call)
           (emit-call instr)
           #t]
          [(arena)
           (let ([imm (fx+ call-arena-offset (di-imm instr))] [d (d-dest instr)])
             (case (cadr info)
               [(in)
                (get L-ms)
                (if (eq? (caddr info) 'i) (begin (get-r d) (mem #x36 imm)) (begin (get-f d) (mem #x39 imm)))]
               [(out)
                (get L-ms)
                (if (eq? (caddr info) 'i) (begin (mem #x28 imm) (set-r d)) (begin (mem #x2B imm) (set-f d)))]))
           #t]
          [else ($oops 'pbwasm "unhandled kind ~s" (car info))])))
    ;; ---- function body ----
    (get L-sub) (set L-pc)
    (op #x03) (op #x40)          ; loop $dispatch
    (do ([t 0 (fx+ t 1)]) ((fx= t n-targets)) (op #x02) (op #x40))
    (get L-pc)
    (op #x0E) (uleb o n-targets)
    (do ([t 0 (fx+ t 1)]) ((fx= t n-targets)) (uleb o t))
    (uleb o 0)
    ;; entry stubs
    (let loop ([entries entries] [t 0])
      (unless (null? entries)
        (op #x0B) ; end of block for target t
        (set! cur t)
        (emit-load-regs (load-set t))
        (get L-ip) (i32 (car entries)) (op #x6B) (set L-base)
        (emit-goto (car entries))
        (loop (cdr entries) (fx+ t 1))))
    ;; blocks
    (do ([j 0 (fx+ j 1)]) ((fx= j n-blocks))
      (op #x0B)
      (set! cur (fx+ n-entries j))
      (let ([start (vector-ref leaders j)]
            [next (if (fx< (fx+ j 1) n-blocks) (vector-ref leaders (fx+ j 1)) #f)])
        (let loop ([k (hashtable-ref off->k start #f)])
          (cond
            [(fx= k n)
             (emit-exit-at (fx+ (item-off (fx- k 1)) instr-bytes))]
            [(and next (fx= (item-off k) next))
             ;; fall through to next block
             (ev! (list 'goto (fx+ cur 1) #f))]
            [(and (fx> k 0)
                  (not (fx= (item-off k)
                            (fx+ (item-off (fx- k 1))
                                 (if (fx= (instr-op (item-instr (fx- k 1))) (constant pb-literal))
                                     (fx+ instr-bytes ptr-bytes)
                                     instr-bytes))))
                  (not (fx= (item-off k) start)))
             ;; skipped over an rp header; continue in interpreter
             (emit-exit-at (item-off k))]
            [(not (supported? (item-instr k)))
             (emit-exit-at (item-off k))]
            [(emit-instr k) (loop (fx+ k 1))]
            [else
             ;; no fallthrough; skip dead code to the next block
             (void)]))))
    (op #x0B) ; end loop
    (op #x00) ; unreachable
    (op #x0B)
    (and (not an) (cons events site)))

  (define (analyze events n-sites)
    ;; `events` has, for each target, events in reverse order
    (let ([fwd (vector-map reverse events)]
          [modin (make-vector n-targets 0)]
          [livein (make-vector n-targets 0)]
          [stores (make-vector n-sites 0)]
          [reloads (make-vector n-sites 0)])
      ;; forward: registers possibly modified since entry, which must
      ;; be stored at an exit or before a C call
      (let loop ()
        (let ([changed? #f])
          (do ([t 0 (fx+ t 1)]) ((fx= t n-targets))
            (let ev-loop ([es (vector-ref fwd t)] [mod (vector-ref modin t)])
              (unless (null? es)
                (let ([e (car es)])
                  (case (car e)
                    [(use) (ev-loop (cdr es) mod)]
                    [(def) (ev-loop (cdr es) (fxior mod (cdr e)))]
                    [(exit)
                     (let ([s (cadr e)]) (vector-set! stores s (fxior mod (vector-ref stores s))))
                     (ev-loop (cdr es) mod)]
                    [(call)
                     (let ([s (cadr e)]) (vector-set! stores s (fxior mod (vector-ref stores s))))
                     (ev-loop (cdr es) 0)]
                    [(goto)
                     (let* ([j (cadr e)] [old (vector-ref modin j)] [new (fxior old mod)])
                       (unless (fx= old new) (vector-set! modin j new) (set! changed? #t)))
                     (ev-loop (cdr es) mod)])))))
          (when changed? (loop))))
      ;; backward: registers whose values are needed, which must be
      ;; loaded at an entry or reloaded after a C call
      (let loop ()
        (let ([changed? #f])
          (do ([t (fx- n-targets 1) (fx- t 1)]) ((fx< t 0))
            (let ([live (fold-left
                         (lambda (live e)
                           (case (car e)
                             [(use) (fxior live (cdr e))]
                             [(def) (fxand live (fxnot (cdr e)))]
                             [(exit) (let ([st (vector-ref stores (cadr e))]) (if (caddr e) (fxior live st) st))]
                             [(goto) (let ([li (vector-ref livein (cadr e))]) (if (caddr e) (fxior live li) li))]
                             [(call) (vector-set! reloads (cadr e) live) (vector-ref stores (cadr e))]))
                         0
                         (vector-ref events t))])
              (unless (fx= live (vector-ref livein t))
                (vector-set! livein t live)
                (set! changed? #t))))
          (when changed? (loop))))
      (list stores reloads livein)))

  ;; Two passes: record and analyze, then emit
  (let* ([rec (let-values ([(o get) (open-bytevector-output-port)]) (emit-body o #f))]
         [an (analyze (car rec) (cdr rec))])
    (let ([body (call-with-bytevector-output
                 (lambda (o)
                   ;; locals: 23 i32, 1 i64, 9 f64
                   (uleb o 3)
                   (uleb o 23) (put-u8 o I32)
                   (uleb o 1) (put-u8 o I64)
                   (uleb o 9) (put-u8 o F64)
                   (emit-body o an)))])
      (cons body entries))))

;; ------------------------------------------------------------
;; Modules

(define (wasm-type-of t)
  (case t
    [(double) F64]
    [(int64) I64]
    [else I32]))

(define (build-module bodies type-list)
  ;; type-list: list of prototypes in type-index order, starting at index 1
  (call-with-bytevector-output
   (lambda (o)
     (put-bytevector o #vu8(0 #x61 #x73 #x6D 1 0 0 0))
     ;; types
     (put-section o 1 (call-with-bytevector-output
                       (lambda (s)
                         (uleb s (fx+ 1 (length type-list)))
                         (put-u8 s #x60) (uleb s 3) (put-u8 s I32) (put-u8 s I32) (put-u8 s I32) (uleb s 1) (put-u8 s I32)
                         (for-each (lambda (proto)
                                     (put-u8 s #x60)
                                     (uleb s (length (cdr proto)))
                                     (for-each (lambda (t) (put-u8 s (wasm-type-of t))) (cdr proto))
                                     (if (eq? (car proto) 'void)
                                         (uleb s 0)
                                         (begin (uleb s 1) (put-u8 s (wasm-type-of (car proto))))))
                                   type-list))))
     ;; imports
     (put-section o 2 (call-with-bytevector-output
                       (lambda (s)
                         (uleb s 2)
                         (put-name s "e") (put-name s "m") (put-u8 s 2) (put-u8 s 0) (uleb s 0)
                         (put-name s "e") (put-name s "t") (put-u8 s 1) (put-u8 s #x70) (put-u8 s 0) (uleb s 0))))
     ;; functions
     (put-section o 3 (call-with-bytevector-output
                       (lambda (s)
                         (uleb s (length bodies))
                         (for-each (lambda (b) (uleb s 0)) bodies))))
     ;; exports
     (put-section o 7 (call-with-bytevector-output
                       (lambda (s)
                         (uleb s (length bodies))
                         (let loop ([i 0] [bodies bodies])
                           (unless (null? bodies)
                             (put-name s (format "f~a" i)) (put-u8 s 0) (uleb s i)
                             (loop (fx+ i 1) (cdr bodies)))))))
     ;; code
     (put-section o 10 (call-with-bytevector-output
                        (lambda (s)
                          (uleb s (length bodies))
                          (for-each (lambda (b) (uleb s (bytevector-length b)) (put-bytevector s b)) bodies)))))))

;; The kernel provides these entries only when it supports translation
(define kernel-supported? (foreign-entry? "(cs)pbwasm_install"))
(define-syntax kernel-procedure
  (syntax-rules ()
    [(_ name (arg ...))
     (if kernel-supported?
         (foreign-procedure name (arg ...) scheme-object)
         (lambda args ($oops 'pbwasm "not supported by this executable")))]))
(define install (kernel-procedure "(cs)pbwasm_install" (scheme-object scheme-object)))
(define take-pending (kernel-procedure "(cs)pbwasm_take_pending" (scheme-object)))
(define take-hot (kernel-procedure "(cs)pbwasm_take_hot" ()))
(define available (kernel-procedure "(cs)pbwasm_available" ()))
(define release (kernel-procedure "(cs)pbwasm_release" (scheme-object)))

(define stopped? #f) ; set when installation fails
(define recording? #f)
(define translating? #f)

(define done-codes (make-weak-eq-hashtable))

(define stats-codes 0)
(define stats-bytes 0)
(define stats-modules 0)
(define stats-ms 0)
(define stats-install-ms 0)
(define stats-released 0)
(define dump-prefix #f) ; for debugging: write each module to a file

;; Chunk indices are reclaimed when translated code objects are
;; collected: `translated` has a weak pair for each translated code
;; object, and the pair's cdr is the code's chunk index. Dead entries
;; are found by a sweep, at most once per collection, before
;; translating more code.
(define translated '())
(define translated-count 0)
(define swept-at -1)

(define (sweep!)
  (let ([gc (collections)])
    (unless (eqv? gc swept-at)
      (set! swept-at gc)
      (set! translated
        (let loop ([l translated] [keep '()])
          (cond
            [(null? l) keep]
            [(bwp-object? (caar l))
             (release (cdar l))
             (set! translated-count (fx- translated-count 1))
             (set! stats-released (fx+ stats-released 1))
             (loop (cdr l) keep)]
            [else (loop (cdr l) (cons (car l) keep))]))))))

;; When code is not translated for lack of chunk indices, reset its
;; `pb-count` counter (if any), so it can be reported again later
(define (reset-count! c)
  (when (fx= (logand ($object-ref 'unsigned-32 c (constant code-data-disp)) #xFF)
             (constant pb-count))
    ($object-set! 'unsigned-32 c (constant code-data-disp) (constant pb-count))))

(define (stop!)
  (set! stopped? #t)
  (set! recording? #f)
  (take-pending #f))

;; translate a list of code objects as one module
(define (translate-codes! codes)
  (let* ([types '()] ; type index 0 is for chunk functions
         [type-index (lambda (proto)
                       (let loop ([l types] [i 1])
                         (cond
                           [(null? l) (set! types (append types (list proto))) i]
                           [(equal? (car l) proto) i]
                           [else (loop (cdr l) (fx+ i 1))])))])
    (sweep!)
    ;; Each function uses a chunk index, so stop at the number available
    (let loop ([codes codes] [bodies '()] [patches '()] [avail (available)])
      (cond
        [(and (pair? codes) (fx= avail 0))
         (for-each reset-count! codes)
         (loop '() bodies patches avail)]
        [(pair? codes)
         (let ([c (car codes)])
           (eq-hashtable-set! done-codes c #t)
           (let ([r (translate-code c type-index)])
             (if r
                 (loop (cdr codes) (cons (car r) bodies) (cons (cons c (cdr r)) patches) (fx- avail 1))
                 (loop (cdr codes) bodies patches avail))))]
        [(null? bodies) 0]
        [else
         (let* ([bodies (reverse bodies)]
                [patches (reverse patches)]
                [bv (build-module bodies types)]
                [_ (when dump-prefix
                     (let ([p (format "~a~a" dump-prefix stats-modules)])
                       (call-with-port (open-file-output-port (string-append p ".wasm") (file-options no-fail))
                         (lambda (o) (put-bytevector o bv)))
                       (with-output-to-file (string-append p ".txt")
                         (lambda () (for-each (lambda (pr) (printf "~s\n" ($code-name (car pr)))) patches))
                         'replace)))]
                [out (make-bytevector (fx* 4 (length bodies)) 0)]
                [t0 (real-time)]
                [r (install bv out)])
           (set! stats-install-ms (+ stats-install-ms (- (real-time) t0)))
           (set! stats-modules (fx+ stats-modules 1))
           (cond
             [(fx< r 0)
              ;; the kernel reports the error; don't try again
              (stop!)
              0]
             [else
           (let loop ([patches patches] [i 0])
             (unless (null? patches)
               (let ([c (caar patches)]
                     [index (bytevector-u32-native-ref out (fx* 4 i))])
                 (set! translated (cons (weak-cons c index) translated))
                 (set! translated-count (fx+ translated-count 1))
                 (let entry-loop ([entries (cdar patches)] [sub 0])
                   (unless (null? entries)
                     ($object-set! 'unsigned-32 c (fx+ (constant code-data-disp) (car entries))
                                   (+ (constant pb-chunk)
                                      (* sub #x100)
                                      (* index #x10000)))
                     (entry-loop (cdr entries) (fx+ sub 1)))))
               (loop (cdr patches) (fx+ i 1))))
           (set! stats-codes (fx+ stats-codes (length bodies)))
           (set! stats-bytes (fx+ stats-bytes (bytevector-length bv)))
           (length bodies)]))]))))

;; find code objects reachable from `x` through relocations
(define (reachable-codes x include-static?)
  (let ([seen (make-eq-hashtable)])
    (let loop ([x x] [acc '()])
      (cond
        [(procedure? x) (loop ($closure-code x) acc)]
        [(and ($code? x)
              (not (eq-hashtable-ref seen x #f))
              (not (eq-hashtable-ref done-codes x #f))
              (or include-static? (not (eqv? ($generation x) (constant static-generation)))))
         (eq-hashtable-set! seen x #t)
         (fold-left (lambda (acc r) (loop r acc))
                    (cons x acc)
                    (let ([rs (((inspect/object x) 'reloc) 'value)])
                      (if (vector? rs) (vector->list rs) rs)))]
        [else acc]))))

(define (time-translate! codes)
  (let* ([t0 (real-time)]
         [r (translate-codes! codes)])
    (set! stats-ms (+ stats-ms (- (real-time) t0)))
    r))

(define (translate-fresh! l)
  ;; avoid reentry, which is possible via `$pbwasm-hot!` in an event handler
  (if translating?
      0
      (dynamic-wind
       (lambda () (set! translating? #t))
       (lambda ()
         (time-translate!
          (reverse
           (fold-left (lambda (acc c)
                        (if (and ($code? c) (not (eq-hashtable-ref done-codes c #f)))
                            (cons c acc)
                            acc))
                      '()
                      l))))
       (lambda () (set! translating? #f)))))

;; The compiler calls `$pbwasm-start!` and `$pbwasm-pending!` around
;; code generation, and `fasl-read` calls them around reading; in
;; `always` mode, code objects created in between are recorded by the
;; kernel and translated by `$pbwasm-pending!`
(set! $pbwasm-start!
  (lambda ()
    (when kernel-supported?
      (let ([record? (and (eq? (enable-pbwasm) 'always) (not stopped?))])
        (when (or record? recording?)
          (set! recording? record?)
          (take-pending record?)))
      (void))))

(set! $pbwasm-pending!
  (lambda ()
    (if recording?
        (let ([l (take-pending #f)])
          (set! recording? #f)
          (if (and (eq? (enable-pbwasm) 'always) (not stopped?))
              (translate-fresh! l)
              0))
        0)))

;; The event handler calls `$pbwasm-hot!` when `pb-count` instructions
;; have reported code that has run enough times
(set! $pbwasm-hot!
  (lambda ()
    (if kernel-supported?
        (let ([l (take-hot)])
          (if (and (enable-pbwasm) (not stopped?))
              (translate-fresh! l)
              0))
        0)))

(set! $pbwasm-supported? (lambda () kernel-supported?))

(set-who! $pbwasm-translate!
  (case-lambda
   [(x) ($pbwasm-translate! x #f)]
   [(x include-static?)
    (unless ($pbwasm-supported?) ($oops who "not supported by this executable"))
    (if stopped?
        0
        (time-translate! (reverse (reachable-codes x include-static?))))]))

(set! $pbwasm-stats
  (lambda ()
    `((codes . ,stats-codes)
      (bytes . ,stats-bytes)
      (modules . ,stats-modules)
      (translate-ms . ,stats-ms)
      (install-ms . ,stats-install-ms)
      (live . ,translated-count)
      (released . ,stats-released)
      (chunks-available . ,(if ($pbwasm-supported?) (available) 0))
      (stopped . ,stopped?))))

;; For debugging: write each module to "<prefix><n>.wasm", and the
;; names of its code objects, in function order, to "<prefix><n>.txt"
(set! $pbwasm-dump!
  (lambda (prefix) (set! dump-prefix prefix)))

)]
   [else (void)])]
 [else (void)])
