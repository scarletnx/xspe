;;;; emitrv64.lisp - writing a block's RV64 code: the host layer of the recompiler on RISC-V 64 (RV64G / LP64D).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every instruction choice (moves, immediates, ALU, shifts, slot/memory loads & stores,
;;;; branches, jumps, calls, returns, atomics, barriers) and frame layout (prologue/epilogue,
;;;; selective callee-saved registers, leaf frame omission, thunks) is derived from DEFABI
;;;; (src/core/abi.lisp), DEFABI-RELOCS (src/isa/rv64/rv64i.lisp), and src/isa/rv64 DEFINSNs
;;;; via emitsolv.lisp and emitcore.lisp.

(in-package :rec)

;;; ---- encoder, DEFABI registers/frame, and DEFABI-RELOCS/DEFINSN packing ----------------------------

(define-rec-word-encoder isa.rv64::rv64 rv64-enc-insn rv64w rec-rv64
  :nop-word (rv64w addi :rd 0 :rs1 0 :imm12 0))

(define-rec-abi-layout :rv64 rv64-abi rv64-frame rv64-call-frame rv64-abi-val rec-rv64-chain-entry-off
  :extra-slots 1 :call-args 5 :chain-fixed-words 3)

(defconstant +rv64-zr+   (rv64-abi-val :reserved :zero) "zero register (DEFABI :reserved :zero)")
(defconstant +rv64-ra+   (rv64-abi-val :reg :link) "link register (DEFABI :link)")
(defconstant +rv64-sp+   (rv64-abi-val :reg :sp) "stack pointer (DEFABI :sp)")
(defconstant +rv64-ip0+  5 "x5 (t0): emitter scratch 0")
(defconstant +rv64-ip1+  6 "x6 (t1): emitter scratch 1")
(defconstant +rv64-a0+   (rv64-abi-val :arg 0) "first integer argument register (DEFABI :args)")
(defconstant +rv64-a1+   (rv64-abi-val :arg 1) "second integer argument register (DEFABI :args)")
(defconstant +rv64-a2+   (rv64-abi-val :arg 2) "third integer argument register (DEFABI :args)")
(defconstant +rv64-ret0+ (rv64-abi-val :result 0) "integer return register (DEFABI :results)")
(defconstant +rv64-fa0+  (abi-float-reg-number (first (abi-args (rv64-abi) :float)))
  "first float argument register (DEFABI :args :float)")
(defconstant +rv64-fret0+ (abi-float-reg-number (first (abi-results (rv64-abi) :float)))
  "first float return register (DEFABI :results :float)")
(defconstant +rv64-frame-size+     (rv64-abi-val :frame :size))
(defconstant +rv64-lr-off+         (rv64-abi-val :frame :lr-off))
(defconstant +rv64-chain-slot+     (rv64-abi-val :frame :extra-base))
(defconstant +rv64-arg-frame-size+ (rv64-abi-val :cframe :size))
(defconstant +rv64-arg-save-base+  (rv64-abi-val :cframe :save-base))

(defmacro rv64-s-word (insn val-key val-reg rs1 imm)
  "encode an S-type store word deriving the split immediate widths directly from DEFINSN fields"
  (let* ((i (rv64-enc-insn insn))
         (fhi (find "IMM12HI" (insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))
         (flo (find "IMM12LO" (insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))
         (vi (gensym "IMM")))
    `(let ((,vi ,imm))
       (declare (type u64 ,vi))
       (rv64w ,insn ,val-key ,val-reg :rs1 ,rs1
              :imm12hi (ldb (byte ,(third fhi) ,(third flo)) ,vi)
              :imm12lo (ldb (byte ,(third flo) 0) ,vi)))))

(defmacro rv64-store (insn rs2 rs1 imm)
  "encode an integer S-type store (sb/sh/sw/sd) with signed 12-bit offset IMM"
  `(rv64-s-word ,insn :rs2 ,rs2 ,rs1 ,imm))

(defmacro rv64-fstore (insn fs2 rs1 imm)
  "encode an FP S-type store (fsw/fsd) with signed 12-bit offset IMM"
  `(rv64-s-word ,insn :fs2 ,fs2 ,rs1 ,imm))

(defmacro define-rv64-reloc-packers ()
  `(progn
     (defun rv64-jimm (d)
       "pack signed byte offset D into JAL's jimm20 field derived from DEFABI-RELOCS :jal"
       (declare (type u64 d))
       ,(core:reloc-pack-field-expr (rv64-abi) :jal 'jimm20 'd))

     (defmacro rv64-branch (insn rs1 rs2 d)
       "encode a B-type branch with signed byte offset D derived from DEFABI-RELOCS :branch"
       (let ((vd (gensym "D")))
         `(let ((,vd ,d))
            (declare (type u64 ,vd))
            ,(core:reloc-pack-word-form (rv64-abi) :branch 'isa.rv64::rv64
                                        `(rv64w ,insn :rs1 ,rs1 :rs2 ,rs2) vd))))))
(define-rv64-reloc-packers)

(defun rec-rv64-jal (rd d)
  "emit JAL RD, D (signed byte offset)"
  (declare (type u8 rd) (type u64 d))
  (rec-rv64 (rv64w jal :rd rd :jimm20 (rv64-jimm d)))
  nil)

;;; ---- DEFINSN-derived scalar ALU, moves, immediates, memory and control (emitsolv.lisp) -------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rv64-solv (key)
    (solv-expand-template key
      :emit-fn 'rec-rv64 :word-macro 'rv64w
      :ip0 '+rv64-ip0+ :ip1 '+rv64-ip1+ :ip2 '+rv64-ip1+
      :mov-fn 'rec-mov :imm-fn 'rec-mov-imm :imm32-fn 'rec-rv64-imm32
      :add-fn 'rec-rv64-add :sub-fn 'rec-rv64-sub :and-fn 'rec-rv64-and
      :or-fn 'rec-rv64-or :shli-fn 'rec-rv64-slli :mem-fn 'rec-rv64-base-mem
      :add-sp-fn 'rec-rv64-add-sp :narrow-fn 'rv64-narrow)))

(defmacro define-rv64-derived-primitives ()
  `(progn
     (defun rec-mov (dst src)
       "host register DST = SRC (derived from DEFINSN)"
       (declare (type u8 dst src))
       (unless (= dst src) ,(rv64-solv :mov))
       nil)

     (defun rec-rv64-add (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :add) nil)
     (defun rec-rv64-sub (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :sub) nil)
     (defun rec-rv64-and (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :and) nil)
     (defun rec-rv64-or  (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :or)  nil)
     (defun rec-rv64-xor (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :xor) nil)
     (defun rec-rv64-mul (dst a b) (declare (type u8 dst a b)) ,(rv64-solv :mul) nil)

     (defun rec-rv64-slli (dst src n)
       (declare (type u8 dst src n))
       (if (= n 0) (rec-mov dst src) ,(rv64-solv :shli))
       nil)

     (defun rec-rv64-srli (dst src n)
       (declare (type u8 dst src n))
       (if (= n 0) (rec-mov dst src) ,(rv64-solv :shri))
       nil)

     (defun rec-rv64-srai (dst src n)
       (declare (type u8 dst src n))
       (if (= n 0) (rec-mov dst src) ,(rv64-solv :srai))
       nil)

     (defun rec-rv64-imm32 (r v)
       "materialize sign-extended 32-bit value V into register R in 1 or 2 instructions (derived from DEFINSN)"
       (declare (type u8 r) (type u64 v))
       ,(rv64-solv :imm32)
       nil)

     (defun rec-mov-imm (r v)
       "materialize any 64-bit value V into register R without clobbering any other register (derived from DEFINSN)"
       (declare (type u8 r) (type u64 v))
       ,(rv64-solv :imm)
       nil)

     (defun rec-rv64-imm64-fixed (r v)
       "materialize any 64-bit value V into register R in exactly 8 words (32 bytes) for live cell repatch"
       (declare (type u8 r) (type u64 v))
       ,(rv64-solv :imm64-fixed)
       nil)

     (defun rec-rv64-add-sp (delta)
       "adjust stack pointer by signed byte DELTA (derived from DEFINSN)"
       (declare (type (signed-byte 32) delta))
       (unless (= delta 0) ,(rv64-solv :add-sp))
       nil)

     (defun rec-rv64-base-mem (size load r base off)
       "load (LOAD 1, zero-extended) or store SIZE bytes (1/2/4/8) of register R at [BASE + OFF] (derived from DEFINSN)"
       (declare (type u8 size load r base) (type u32 off))
       (if (= load 1) ,(rv64-solv :load-mem) ,(rv64-solv :store-mem))
       nil)

     (defun rec-rv64-jump-raw (d)
       (declare (type u64 d))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :jump) mark))

     (defun rec-rv64-jump-reg (r) (declare (type u8 r)) ,(rv64-solv :jump-reg) nil)
     (defun rec-rv64-ret () ,(rv64-solv :ret) nil)
     (defun rec-rv64-call-reg (r) (declare (type u8 r)) ,(rv64-solv :call-reg) nil)

     (defun rec-rv64-call-aot (addr kind)
       "emit PC-relative AUIPC + JALR call to ADDR noted as KIND (derived from DEFINSN)"
       (declare (type u64 addr) (type u8 kind))
       ,(rv64-solv :call-aot)
       nil)

     (defun rec-rv64-aot-addr (r sym)
       "register R = address of SYM via PC-relative AUIPC + ADDI noted kind 4 (derived from DEFINSN)"
       (declare (type u8 r) (type u32 sym))
       ,(rv64-solv :addr-aot)
       nil)

     (defun rec-aot-emit-jump (pc kind)
       "emit a +/-2 GiB PC-relative jump to PC noted as KIND (derived from DEFINSN)"
       (declare (type u64 pc) (type u8 kind))
       ,(rv64-solv :jump-aot)
       nil)

     (defun rec-rv64-branch-eq (a b)
       (declare (type u8 a b))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :branch-eq) mark))

     (defun rec-rv64-branch-ne (a b)
       (declare (type u8 a b))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :branch-ne) mark))

     (defun rec-rv64-branch-geu (a b)
       (declare (type u8 a b))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :branch-geu) mark))

     (defun rec-rv64-branch-ltu (a b)
       (declare (type u8 a b))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :branch-ltu) mark))

     (defun rec-aot-emit-branch-z-skip (r nz)
       "emit a skip branch when R /= 0 (NZ = 1) or R = 0 (NZ = 0) -> patch pos (derived from DEFINSN)"
       (declare (type u8 r nz))
       (let ((mark 0)) (declare (type u32 mark)) ,(rv64-solv :branch-z) mark))

     (defun rec-aot-jump-len () ,(or (isa-solved :jump-len) 8))))
(define-rv64-derived-primitives)

;;; ---- state, guest memory, and intra-block branch patching ------------------------------------------

(defun rec-rv64-ctx (size load r off)
  "load or store SIZE bytes (1/2/4/8) of register R at [context + OFF]"
  (declare (type u8 size load r) (type u32 off))
  (rec-rv64-base-mem size load r (rec-reg :context) off))

(defmacro rv64-narrow (dst src width)
  "zero-extend SRC's low WIDTH bits into DST"
  (let ((vd (gensym "D")) (vs (gensym "S")) (vw (gensym "W")))
    `(let ((,vd ,dst) (,vs ,src) (,vw ,width))
       (declare (type u8 ,vd ,vs ,vw))
       (if (>= ,vw 64)
           (rec-mov ,vd ,vs)
           (progn (rec-rv64-slli ,vd ,vs (- 64 ,vw))
                  (rec-rv64-srli ,vd ,vd (- 64 ,vw)))))))

(defmacro rv64-insert (dst src pos width)
  "insert SRC's low WIDTH bits into DST starting at bit POS (DST =/= +rv64-ip1+, SRC =/= +rv64-ip1+)"
  (let ((vd (gensym "D")) (vs (gensym "S")) (vp (gensym "P")) (vw (gensym "W")))
    `(let* ((,vd ,dst) (,vs ,src) (,vp ,pos) (,vw ,width)
            (mask (ash (1- (ash 1 ,vw)) ,vp)))
       (declare (type u8 ,vd ,vs ,vp ,vw) (type u64 mask))
       (rec-mov-imm +rv64-ip1+ (wrap 64 (lognot mask)))
       (rec-rv64-and ,vd ,vd +rv64-ip1+)
       (rec-rv64-slli +rv64-ip1+ ,vs (- 64 ,vw))
       (rec-rv64-srli +rv64-ip1+ +rv64-ip1+ (- 64 ,vw ,vp))
       (rec-rv64-or ,vd ,vd +rv64-ip1+))))

(define-rec-state rec-rv64-ctx rv64-narrow rv64-insert +rv64-ip0+ +rv64-ip1+)

(defun rec-rv64-mem (load width r addr)
  "load (LOAD 1, zero-extended) or store WIDTH bits (8/16/32/64) of R at [membase + ADDR]"
  (declare (type u8 load width r addr))
  (rec-rv64-add +rv64-ip0+ (rec-reg :membase) addr)
  (rec-rv64-base-mem (case width (8 1) (16 2) (32 4) (t 8)) load r +rv64-ip0+ 0)
  nil)

(defmacro define-rec-wide-space (state)
  "STATE's memory, the wide space, for RV64 recompiled code (DEFMEM :space with no :slot)"
  (let ((m (core::find-mem state)))
    (unless (and (getf m :space) (null (getf m :slot)))
      (error "define-rec-wide-space: ~S's memory is not the wide space (DEFMEM :space with no :slot): ~S"
             state m))
    `(progn
       (defun rec-rv64-space (load width r addr)
         (declare (type u8 load width r addr))
         (rec-rv64-mem load width r addr))
       (defun rec-space-stored (addr nbytes)
         (declare (type u8 addr nbytes) (ignore addr nbytes)) nil)
       (defun rec-space-store-check () nil))))

(defun rec-emit-jmp (target)
  "unconditional jump to TARGET offset in *rec-code*"
  (declare (type u32 target))
  (rec-rv64-jump-raw (wrap 64 (- target *rec-pos*)))
  nil)

(define-rec-reloc-patcher :rv64 isa.rv64::rv64)

(defmacro rv64-skip () '(rec-rv64-jump-raw 0))

;;; ---- DEFABI-derived frame, chaining, and table probe -----------------------------------------------

(define-rec-fixed-frame-aot +rv64-ip1+ :custom-choose-saved t)

(define-rec-derived-frame :rv64
  :extra-slots 1 :a0 +rv64-a0+ :a1 +rv64-a1+ :a2 +rv64-a2+
  :sp +rv64-sp+ :lr +rv64-ra+ :mem-fn rec-rv64-base-mem :add-sp-fn rec-rv64-add-sp
  :chain-epilogue (progn
                    (rec-rv64-base-mem 8 1 +rv64-ip0+ +rv64-sp+ +rv64-chain-slot+)
                    (rec-rv64-base-mem 4 1 +rv64-ip1+ +rv64-ip0+ 0)
                    (rec-rv64 (rv64w addw :rd +rv64-ret0+ :rs1 +rv64-ret0+ :rs2 +rv64-ip1+)))
  :ret-insn (rec-rv64-ret))

(define-rec-cell-repatch 32 28 rec-rv64-imm64-fixed)

(defun rec-rv64-record-add (base off v sub)
  "add V (or subtract when SUB is 1) to the u32 chain record field at [BASE + OFF] (clobbers ip0/ip1)"
  (declare (type u8 base sub) (type u32 off v))
  (rec-rv64-base-mem 4 1 +rv64-ip0+ base off)
  (let ((d (if (= sub 1) (wrap 64 (- (wrap 64 v))) (wrap 64 v))))
    (declare (type u64 d))
    (if (and (>= (sext 64 d) -2048) (<= (sext 64 d) 2047))
        (rec-rv64 (rv64w addiw :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 (ldb (byte 12 0) d)))
        (progn (rec-mov-imm +rv64-ip1+ d)
               (rec-rv64 (rv64w addw :rd +rv64-ip0+ :rs1 +rv64-ip0+ :rs2 +rv64-ip1+)))))
  (rec-rv64-base-mem 4 0 +rv64-ip0+ base off)
  nil)

(defmacro rv64-link-epoch-page (off)
  `(progn
     (rec-rv64-base-mem 1 1 31 28 ,off)
     (rec-rv64-slli 31 31 3)
     (rec-rv64-add 31 30 31)
     (rec-rv64-base-mem 8 1 31 31 0)
     (rec-rv64-branch-ltu +rv64-ip1+ 31)))

(define-rec-probe-stub
  :ctx rec-rv64-ctx :key 29 :tbl 30
  :shr-key (rec-rv64-srli 11 29 shift)
  :mul (rec-rv64-mul 11 11 30)
  :shr-slot (rec-rv64-srli 11 11 (- 64 bits))
  :add1-key (rec-rv64 (rv64w addi :rd 29 :rs1 29 :imm12 1))
  :load-tag-acq (progn
                  (rec-rv64-slli 31 11 3)
                  (rec-rv64-add 31 30 31)
                  (rec-rv64-base-mem 8 1 +rv64-ip1+ 31 0)
                  (rec-rv64 (rv64w fence :fm 0 :pred #b0010 :succ #b0011 :rs1 0 :rd 0)))
  :beq-tag (rec-rv64-branch-eq +rv64-ip1+ 29)
  :bez-tag (rec-aot-emit-branch-z-skip +rv64-ip1+ 0)
  :next-slot (progn
               (rec-rv64 (rv64w addi :rd 11 :rs1 11 :imm12 1))
               (rec-mov-imm 31 (- (ash 1 bits) 1))
               (rec-rv64-and 11 11 31))
  :jmp (rec-emit-jmp loop)
  :load-u8 (progn (rec-rv64-add 31 30 11)
                  (rec-rv64-base-mem 1 1 +rv64-ip1+ 31 0))
  :bnz-u8 (rec-aot-emit-branch-z-skip +rv64-ip1+ 1)
  :sub1-u32 (rec-rv64 (rv64w addiw :rd +rv64-ip1+ :rs1 +rv64-ip1+ :imm12 (ldb (byte 12 0) -1)))
  :load-left (rec-rv64-base-mem 4 1 30 7 4)
  :bgeu-u32 (progn (rv64-narrow +rv64-ip1+ +rv64-ip1+ 32)
                   (rec-rv64-branch-geu +rv64-ip1+ 30))
  :load-entry (progn (rec-rv64-slli 31 11 2)
                     (rec-rv64-add 31 30 31)
                     (rec-rv64-base-mem 4 1 +rv64-ip0+ 31 0))
  :add-base (rec-rv64-add +rv64-ip0+ 30 +rv64-ip0+)
  :inc-probed (progn
                (rec-rv64-base-mem 4 1 30 7 36)
                (rec-rv64 (rv64w addiw :rd 30 :rs1 30 :imm12 1))
                (rec-rv64-base-mem 4 0 30 7 36))
  :zero-ret (rec-mov +rv64-ip0+ +rv64-zr+)
  :ret-insn (rec-rv64-ret))

(define-rec-link-helpers :write-from-at t)

(defun rec-emit-link-probe (hit)
  "call RV64 table probe stub; jump to HIT if entry in t0 (+rv64-ip0+) is nonzero"
  (declare (type u32 hit))
  (if (/= *rec-blk-key-hi* 0)
      (progn
        (rec-rv64-ctx (if (= *rec-pc-bytes* 8) 8 4) 1 29 (rec-pc-off))
        (rec-mov-imm +rv64-ip0+ *rec-blk-key-hi*)
        (rec-rv64-or 29 29 +rv64-ip0+)
        (rec-mov-imm +rv64-ip0+ (+ *rec-probe-stub* *rec-probe-stub-keyed-off*)))
      (rec-mov-imm +rv64-ip0+ *rec-probe-stub*))
  (rec-rv64-call-reg +rv64-ip0+)
  (rec-rv64 (rv64-branch bne +rv64-ip0+ +rv64-zr+ (wrap 64 (- hit *rec-pos*))))
  nil)

(defun rec-emit-link (n cost)
  "RV64 linked block exit (2-way inline cache, direct post-prologue chain jump, optional table probe)"
  (declare (type u32 n cost))
  (emit-rec-two-way-link
    :begin (progn
             (rec-rv64-base-mem 8 1 7 +rv64-sp+ +rv64-chain-slot+)
             (rec-rv64-record-add 7 0 n 0)
             (rec-rv64-record-add 7 4 cost 1)
             (rec-rv64-record-add 7 16 *rec-native-before* 0))
    :zero-ret (rec-mov +rv64-a0+ +rv64-zr+)
    :load-cell (rec-rv64-imm64-fixed 28 (host-code-link-at *rec-cell-now*))
    :guard-byte (progn (rec-rv64-ctx 1 1 +rv64-ip0+ *rec-chain-guard*)
                       (rec-aot-emit-branch-z-skip +rv64-ip0+ 1))
    :step-inst (progn
                 (rec-rv64-base-mem 4 1 +rv64-ip0+ 7 40)
                 (rec-rv64-slli +rv64-ip0+ +rv64-ip0+ (if (= *rec-link-ways* 2) 6 5))
                 (rec-rv64-add 28 28 +rv64-ip0+))
    :load-pc (progn
               (rec-rv64-ctx (if (= *rec-pc-bytes* 8) 8 4) 1 29 (rec-pc-off))
               (when (>= *rec-link-ctx-off* 0)
                 (rec-rv64-ctx 8 1 +rv64-ip0+ *rec-link-ctx-off*)
                 (rec-rv64-xor 29 29 +rv64-ip0+)))
    :load-entry-zero (progn (rec-rv64-base-mem 8 1 +rv64-ip0+ 28 0)
                            (rec-aot-emit-branch-z-skip +rv64-ip0+ 0))
    :test-key (progn (rec-rv64-base-mem 8 1 +rv64-ip1+ 28 8)
                     (rec-rv64-branch-ne +rv64-ip1+ 29))
    :epoch-prep (progn (rec-rv64-base-mem 8 1 +rv64-ip1+ 28 24)
                       (rec-rv64-base-mem 8 1 30 7 48))
    :epoch-page rv64-link-epoch-page
    :test-short (progn (rec-rv64-base-mem 4 1 +rv64-ip1+ 28 16)
                       (rec-rv64-base-mem 4 1 30 7 4)
                       (rec-rv64-branch-ltu 30 +rv64-ip1+))
    :emit-hit (progn
                (rec-rv64 (rv64w addi :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 (rec-rv64-chain-entry-off)))
                (rec-rv64-jump-reg +rv64-ip0+))
    :advance-way1 (rec-rv64 (rv64w addi :rd 28 :rs1 28 :imm12 32))
    :store-missed (rec-rv64-base-mem 8 0 28 7 8)
    :probe (rec-emit-link-probe hit))
  nil)

;;; ---- scalar host protocol, exits, traps, seeds and calls --------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-host-fp-reset-word () 0)
  (defun rec-host-fp-mode-entry-bytes () 0))
(defun rec-fp-reset-word () 0)

(define-rec-scalar-host)
(define-rec-block-exit +rv64-ret0+ rv64-skip)

(define-rec-scalar-ops
  :ctx rec-rv64-ctx :ip0 +rv64-ip0+ :ip1 +rv64-ip1+
  :and32 (rec-rv64-and +rv64-ip1+ +rv64-ip1+ +rv64-ip0+)
  :or32  (rec-rv64-or  +rv64-ip1+ +rv64-ip1+ +rv64-ip0+)
  :seed-zero (progn (rec-rv64-and +rv64-ip1+ +rv64-ip1+ +rv64-ip0+)
                    (rec-aot-emit-branch-z-skip +rv64-ip1+ 1))
  :seed-nonzero (progn (rec-rv64-and +rv64-ip1+ +rv64-ip1+ +rv64-ip0+)
                       (when (/= expect mask) (rec-mov-imm +rv64-ip0+ expect))
                       (rec-rv64-branch-ne +rv64-ip1+ +rv64-ip0+)))

(defun rec-trap-check (r)
  "branch to fallback when low 32 bits of R /= 0 -> patch pos"
  (declare (type u8 r))
  (rec-rv64 (rv64w addiw :rd +rv64-ip0+ :rs1 r :imm12 0))
  (rec-aot-emit-branch-z-skip +rv64-ip0+ 1))

(defun rec-cond-skip (r)
  "branch past instruction body when low 32 bits of R = 0 -> patch pos"
  (declare (type u8 r))
  (rec-rv64 (rv64w addiw :rd +rv64-ip0+ :rs1 r :imm12 0))
  (rec-aot-emit-branch-z-skip +rv64-ip0+ 0))

(defun rec-emit-entry-call (addr kind)
  "call runtime entry ADDR: PC-relative AUIPC + JALR in AOT mode, else imm64 + JALR"
  (declare (type u64 addr) (type u8 kind))
  (if (= *rec-aot* 1)
      (rec-rv64-call-aot addr kind)
      (progn (rec-mov-imm +rv64-ip0+ addr)
             (rec-rv64-call-reg +rv64-ip0+)))
  nil)

(defun rec-rv64-step-continues ()
  "branch past early exit if C bool return in a0 (low byte) is 0 -> patch pos"
  (rec-rv64 (rv64w andi :rd +rv64-ip0+ :rs1 +rv64-ret0+ :imm12 #xFF))
  (rec-aot-emit-branch-z-skip +rv64-ip0+ 0))

(defun rec-mov-u32 (dst src)
  "zero-extend low 32 bits of SRC into DST"
  (declare (type u8 dst src))
  (rec-rv64-slli dst src 32)
  (rec-rv64-srli dst dst 32)
  nil)

(defun rec-emit-mask-u32 (dst src mask)
  "DST = (u32)SRC & MASK (zero-extended to 64 bits)"
  (declare (type u8 dst src) (type u32 mask))
  (cond ((= mask #xFFFFFFFF) (rec-mov-u32 dst src))
        ((<= mask #x7FF) (rec-rv64 (rv64w andi :rd dst :rs1 src :imm12 mask)))
        (t (rec-mov-imm +rv64-ip0+ mask)
           (rec-rv64-and dst src +rv64-ip0+)))
  nil)

(defun rec-emit-cmp-u32-branch (r limit mode)
  "compare 32-bit R against unsigned LIMIT and branch: MODE 0: <, 1: >=, 2: > -> patch pos"
  (declare (type u8 r mode) (type u32 limit))
  (rec-mov-imm +rv64-ip0+ limit)
  (cond ((= mode 0) (rec-rv64 (rv64-branch bltu r +rv64-ip0+ 0)))
        ((= mode 1) (rec-rv64 (rv64-branch bgeu r +rv64-ip0+ 0)))
        (t (rec-rv64 (rv64-branch bltu +rv64-ip0+ r 0))))
  *rec-pos*)

(defun rec-emit-test-u32-nz (r mask)
  "branch out when ((u32)(R & MASK)) != 0 -> patch pos"
  (declare (type u8 r) (type u32 mask))
  (rec-emit-mask-u32 +rv64-ip0+ r mask)
  (rec-rv64 (rv64-branch bne +rv64-ip0+ +rv64-zr+ 0))
  *rec-pos*)

(defun rec-emit-stack-add (r imm32)
  "R += (u32)IMM32 (signed 32-bit delta)"
  (declare (type u8 r) (type u32 imm32))
  (rec-mov-imm +rv64-ip0+ (sext 32 imm32))
  (rec-rv64-add r r +rv64-ip0+)
  nil)

(define-rec-guest-guards
  :ctx rec-rv64-ctx :ip0 +rv64-ip0+ :acc 30 :tmp 31 :a0 +rv64-a0+ :a1 +rv64-a1+
  :sub-imm32-in-place (unless (= base 0)
                        (rec-mov-imm +rv64-ip0+ base)
                        (rec-rv64-sub dst dst +rv64-ip0+)
                        (rec-mov-u32 dst dst))
  :sub-imm32-copy (if (= base 0)
                      (rec-mov-u32 dst src)
                      (progn (rec-mov-imm +rv64-ip0+ base)
                             (rec-rv64-sub dst src +rv64-ip0+)
                             (rec-mov-u32 dst dst)))
  :sub-imm32-gpr (unless (= base 0)
                   (rec-mov-imm +rv64-ip0+ base)
                   (rec-rv64-sub 31 31 +rv64-ip0+))
  :add-base-u32 (rec-rv64-add h base +rv64-ip0+)
  :code-line-sub (progn (rec-mov-imm l base)
                        (rec-rv64-sub k addr l)
                        (rec-mov-u32 k k))
  :code-line-shr (rec-rv64-srli k k shift)
  :code-line-load-bnz (progn (rec-rv64-add +rv64-ip0+ l k)
                             (rec-rv64 (rv64w lbu :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 0))
                             (rec-rv64 (rv64-branch bne +rv64-ip0+ +rv64-zr+ 0))
                             *rec-pos*)
  :stack-sub64 (rec-rv64-sub k h membase)
  :stack-shr64 (rec-rv64-srli k k shift)
  :stack-load-bnz (progn (rec-rv64-add +rv64-ip0+ l k)
                         (rec-rv64 (rv64w lbu :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 0))
                         (rec-rv64 (rv64-branch bne +rv64-ip0+ +rv64-zr+ 0))
                         *rec-pos*)
  :xor64 (rec-rv64-xor 30 30 31)
  :xor3 (rec-rv64-xor dst a b)
  :or64 (rec-rv64-or 30 30 31)
  :guard-finish (progn (rec-rv64 (rv64-branch bne 30 +rv64-zr+ 0))
                       *rec-pos*)
  :save-cell-chain (progn
                     (rec-rv64-add-sp (- +rv64-arg-frame-size+))
                     (rec-rv64-base-mem 8 0 7 +rv64-sp+ +rv64-arg-save-base+)
                     (rec-rv64-base-mem 8 0 28 +rv64-sp+ (+ +rv64-arg-save-base+ 8)))
  :cell-index-shift (progn (rec-rv64-sub +rv64-a1+ 28 +rv64-ip0+)
                           (rec-rv64-srli +rv64-a1+ +rv64-a1+ 5))
  :restore-cell-chain (progn
                        (rec-rv64-base-mem 8 1 7 +rv64-sp+ +rv64-arg-save-base+)
                        (rec-rv64-base-mem 8 1 28 +rv64-sp+ (+ +rv64-arg-save-base+ 8))
                        (rec-rv64-add-sp +rv64-arg-frame-size+))
  :guard-call-bnz (progn (rec-rv64 (rv64w andi :rd +rv64-ip0+ :rs1 +rv64-ret0+ :imm12 #xFF))
                         (rec-rv64 (rv64-branch bne +rv64-ip0+ +rv64-zr+ 0))
                         *rec-pos*))

(define-rec-call-helpers
  :ctx rec-rv64-ctx :ip0 +rv64-ip0+ :ip1 +rv64-ip1+
  :save-args-fn rec-rv64-save-args :restore-args-fn rec-rv64-restore-args
  :mask-clear-fn rec-rv64-mask-clear :chain-pos-fn rec-rv64-chain-pos
  :sp-sub-arg (rec-rv64-add-sp (- +rv64-arg-frame-size+))
  :sp-add-arg (rec-rv64-add-sp +rv64-arg-frame-size+)
  :save-arg-k (rec-rv64-base-mem 8 0 r +rv64-sp+ (+ +rv64-arg-save-base+ (* 8 k)))
  :load-arg-k (rec-rv64-base-mem 8 1 (+ +rv64-a1+ k) +rv64-sp+ (+ +rv64-arg-save-base+ (* 8 k)))
  :mask-clear-branch (progn (rec-rv64-and +rv64-ip1+ +rv64-ip1+ +rv64-ip0+)
                            (rec-aot-emit-branch-z-skip +rv64-ip1+ 0))
  :load-chain-r (rec-rv64-base-mem 8 1 r +rv64-sp+ +rv64-chain-slot+)
  :load-chain-u32 (rec-rv64-base-mem 4 1 r r 0)
  :add-chain-imm (rec-rv64 (rv64w addiw :rd r :rs1 r :imm12 i))
  :chain-add-native (progn (rec-rv64-base-mem 8 1 7 +rv64-sp+ +rv64-chain-slot+)
                           (rec-rv64-record-add 7 16 delta 0)))

(define-rec-scalar-calls +rv64-a0+ +rv64-a1+ +rv64-a2+ +rv64-ret0+ rec-rv64-save-args rec-rv64-restore-args rec-rv64-step-continues rec-rv64-mask-clear
  :fallback-chain t :call-chain t :chain-pos rec-rv64-chain-pos)

(defun rec-emit-zero-wait-note (addr pos scratch)
  "record a zero-wait load at block index POS in the u32[2] at ADDR: z[0] += 1, z[1] = chain->total + POS + 1"
  (declare (type u64 addr) (type u32 pos) (type u8 scratch))
  (rec-mov-imm scratch addr)
  (rec-rv64-record-add scratch 0 1 0)
  (rec-rv64-chain-pos +rv64-ip1+ (+ pos 1))
  (rec-rv64-base-mem 4 0 +rv64-ip1+ scratch 4)
  nil)

;;; ---- ahead-of-time host hooks (aot.lisp) ------------------------------------------------------------

(defun rec-aot-cmp-npc-jne (pc)
  "compare stored next pc (t1 = +rv64-ip1+) with PC; branch if not equal -> patch pos"
  (declare (type u64 pc))
  (rec-mov-imm +rv64-ip0+ pc)
  (rec-rv64-branch-ne +rv64-ip1+ +rv64-ip0+))

(defun rec-aot-emit-branch-z (reg nz target kind)
  "branch directly to TARGET (noted as KIND) when REG /= 0 (NZ = 1) or REG = 0 (NZ = 0)"
  (declare (type u8 reg nz kind) (type u64 target))
  (let ((over (rec-aot-emit-branch-z-skip reg (- 1 nz))))
    (declare (type u32 over))
    (rec-rv64-jump-raw 0)
    (rec-aot-note target kind)
    (rec-patch-rel32 over))
  nil)

(defun rec-aot-jump-notes () 2)

(define-rec-aot-dense-indirect
  :ctx rec-rv64-ctx :ip1 +rv64-ip1+ :a0 +rv64-a0+
  :range-check (progn
                 (rec-mov-imm +rv64-ip0+ base)
                 (rec-rv64-sub +rv64-ip0+ +rv64-ip1+ +rv64-ip0+)
                 (rec-mov-imm 7 (* 8 ncode))
                 (rec-rv64-branch-geu +rv64-ip0+ 7))
  :load-entry-zero (progn
                     (rec-rv64-srli +rv64-ip0+ +rv64-ip0+ 3)
                     (rec-rv64-slli +rv64-ip0+ +rv64-ip0+ 2)
                     (rec-rv64-aot-addr 7 table-sym)
                     (rec-rv64-add 7 7 +rv64-ip0+)
                     (rec-rv64-base-mem 4 1 7 7 0)
                     (rec-aot-emit-branch-z-skip 7 0))
  :compute-target-inline (progn
                           (rec-rv64-aot-addr +rv64-ip0+ text-sym)
                           (rec-rv64-add +rv64-ip0+ +rv64-ip0+ 7)
                           (rec-rv64 (rv64w addi :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 (ldb (byte 12 0) -1))))
  :compute-target-stub (progn
                         (rec-rv64-aot-addr +rv64-ip0+ text-sym)
                         (rec-rv64-add +rv64-ip0+ +rv64-ip0+ 7)
                         (rec-rv64 (rv64w addi :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 (ldb (byte 12 0) (- (the (signed-byte 32) save-k) 1)))))
  :jump-target (rec-rv64-jump-reg +rv64-ip0+))

;;; ---- atomics and memory ordering (derived from core:atomic-strategy & core:order) ------------------

(defmacro rv64-atomic-ll (width rd rs1)
  (let* ((st (atomic-strategy 'isa.rv64::rv64 :op :cas :width width :order :seq-cst))
         (ll (getf st :ll)) (f (getf st :ll-fields)))
    (unless ll (error "emitrv64: no atomic LL strategy for width ~D" width))
    `(rec-rv64 (rv64w ,(insn-name ll) ,@f :rs1 ,rs1 :rd ,rd))))

(defmacro rv64-atomic-sc (width rd rs2 rs1)
  (let* ((st (atomic-strategy 'isa.rv64::rv64 :op :cas :width width :order :seq-cst))
         (sc (getf st :sc)) (f (getf st :sc-fields)))
    (unless sc (error "emitrv64: no atomic SC strategy for width ~D" width))
    `(rec-rv64 (rv64w ,(insn-name sc) ,@f :rs2 ,rs2 :rs1 ,rs1 :rd ,rd))))

(defmacro rv64-atomic-amo-dispatch (op-var width rs2 rs1 rd)
  `(case ,op-var
     ,@(loop for (code kw) in '((#x25 :add) (#x26 :and) (#x27 :or) (#x28 :xor) (t :swap))
             for st = (atomic-strategy 'isa.rv64::rv64 :op kw :width width :order :seq-cst)
             for insn = (getf st :insn)
             for f = (getf st :fields)
             do (unless (and (eq (getf st :kind) :direct) insn)
                  (error "emitrv64: no direct atomic ~S at width ~D" kw width))
             collect `(,code (rec-rv64 (rv64w ,(insn-name insn) ,@f :rs2 ,rs2 :rs1 ,rs1 :rd ,rd))))))

(defun rec-rv64-aot-atomic-subword (op wc rd val)
  "8-bit (WC 0) or 16-bit (WC 1) atomic RMW/CAS via 32-bit container LL/SC derived from
   core:atomic-strategy; byte addr in +rv64-ip0+, rb value in VAL (a scratch temp)"
  (declare (type u8 op wc rd val))
  (let ((bits (if (= wc 0) 8 16))
        (mask (if (= wc 0) #xFF #xFFFF))
        (sh (rec-temp))
        (smask (rec-temp))
        (aux (rec-temp)))
    (declare (type u8 bits sh smask aux) (type u32 mask))
    ;; sh = (ea & 3) << 3; +rv64-ip0+ = aligned word addr (ea & ~3)
    (rec-rv64 (rv64w andi :rd sh :rs1 +rv64-ip0+ :imm12 3))
    (rec-rv64-slli sh sh 3)
    (rec-rv64 (rv64w andi :rd +rv64-ip0+ :rs1 +rv64-ip0+ :imm12 (ldb (byte 12 0) -4)))
    (rec-mov-imm smask mask)
    (rec-rv64-and val val smask)
    (rec-rv64 (rv64w sll :rd val :rs1 val :rs2 sh))
    (when (= op #x24)
      (rec-rv64-and aux +rv64-a0+ smask)
      (rec-rv64 (rv64w sll :rd aux :rs1 aux :rs2 sh)))
    (rec-rv64 (rv64w sll :rd smask :rs1 smask :rs2 sh))
    (let ((again *rec-pos*) (differ 0))
      (declare (type u32 again differ))
      (rv64-atomic-ll 8 +rv64-ip1+ +rv64-ip0+)
      (if (= op #x24)
          (progn
            ;; +rv64-a0+ = old lane bits (shifted); aux = expected lane bits (shifted)
            (rec-rv64-and +rv64-a0+ +rv64-ip1+ smask)
            (setq differ (rec-rv64-branch-ne +rv64-a0+ aux))
            (rec-rv64-xor +rv64-ip1+ +rv64-ip1+ aux)
            (rec-rv64-or +rv64-ip1+ +rv64-ip1+ val)
            (rv64-atomic-sc 8 +rv64-a0+ +rv64-ip1+ +rv64-ip0+)
            (rec-rv64 (rv64-branch bne +rv64-a0+ +rv64-zr+ (wrap 64 (- again *rec-pos*))))
            (rec-mov +rv64-a0+ aux)
            (rec-patch-rel32 differ)
            (rec-rv64 (rv64w srl :rd +rv64-ip1+ :rs1 +rv64-a0+ :rs2 sh)))
          (progn
            ;; aux = old lane bits (shifted); +rv64-ip1+ = new 32-bit word
            (rec-rv64-and aux +rv64-ip1+ smask)
            (cond ((= op #x29)
                   (rec-rv64-xor +rv64-ip1+ +rv64-ip1+ aux)
                   (rec-rv64-or +rv64-ip1+ +rv64-ip1+ val))
                  ((= op #x25)
                   (rec-rv64-add +rv64-a0+ aux val)
                   (rec-rv64-and +rv64-a0+ +rv64-a0+ smask)
                   (rec-rv64-xor +rv64-ip1+ +rv64-ip1+ aux)
                   (rec-rv64-or +rv64-ip1+ +rv64-ip1+ +rv64-a0+))
                  ((= op #x26)
                   (rec-rv64-and +rv64-a0+ aux val)
                   (rec-rv64-xor +rv64-ip1+ +rv64-ip1+ aux)
                   (rec-rv64-or +rv64-ip1+ +rv64-ip1+ +rv64-a0+))
                  ((= op #x27)
                   (rec-rv64-or +rv64-ip1+ +rv64-ip1+ val))
                  (t
                   (rec-rv64-xor +rv64-ip1+ +rv64-ip1+ val)))
            (rv64-atomic-sc 8 +rv64-a0+ +rv64-ip1+ +rv64-ip0+)
            (rec-rv64 (rv64-branch bne +rv64-a0+ +rv64-zr+ (wrap 64 (- again *rec-pos*))))
            (rec-rv64 (rv64w srl :rd +rv64-ip1+ :rs1 aux :rs2 sh)))))
    (rv64-narrow +rv64-ip1+ +rv64-ip1+ bits)
    (rec-store-gpr rd +rv64-ip1+)
    (rec-temp-free aux +no-reg+)
    (rec-temp-free smask +no-reg+)
    (rec-temp-free sh +no-reg+))
  nil)

;; RVWMO keeps none; FENCE names the accesses before (PRED) and after (SUCC), R 2 and W 1. FM 8 is FENCE.TSO ([RVUNPRIV] 2.7)
(define-rec-order :keeps ()
  :barriers (((:ll) 2 (rec-rv64 (rv64w fence :fm 0 :pred 2 :succ 2 :rs1 0 :rd 0)))
             ((:ll :ls) 2 (rec-rv64 (rv64w fence :fm 0 :pred 2 :succ 3 :rs1 0 :rd 0)))
             ((:ss) 2 (rec-rv64 (rv64w fence :fm 0 :pred 1 :succ 1 :rs1 0 :rd 0)))
             ((:ls :ss) 2 (rec-rv64 (rv64w fence :fm 0 :pred 3 :succ 1 :rs1 0 :rd 0)))
             ((:ll :ls :ss) 2 (rec-rv64 (rv64w fence :fm 8 :pred 3 :succ 3 :rs1 0 :rd 0)))
             ((:ll :ls :ss :sl) 3 (rec-rv64 (rv64w fence :fm 0 :pred 3 :succ 3 :rs1 0 :rd 0)))))

(defun rec-aot-emit-atomic (op wc rd ra rb)
  "emit RV64A sequentially-consistent atomic derived from core:atomic-strategy with state flushed"
  (declare (type u8 op wc rd ra rb))
  (if (= op #x2A)
      (when (/= wc 3) (rec-rv64 (rv64w fence :fm 0 :pred 3 :succ 3 :rs1 0 :rd 0)))   ; every kind but the compiler's own
      (let ((val (rec-temp)))
        (declare (type u8 val))
        ;; load rb and (for CAS) expected rd before +rv64-ip0+ so far context offsets never clobber +rv64-ip0+
        (rec-load-gpr val rb)
        (when (= op #x24) (rec-load-gpr +rv64-a0+ rd))
        (rec-load-gpr +rv64-ip0+ ra)
        (rec-rv64-add +rv64-ip0+ (rec-reg :membase) +rv64-ip0+)
        (if (< wc 2)
            (rec-rv64-aot-atomic-subword op wc rd val)
            (progn
              (cond ((= op #x24)
                     (let ((exp (rec-temp)))
                       (declare (type u8 exp))
                       (if (= wc 2)
                           (rec-rv64 (rv64w addiw :rd exp :rs1 +rv64-a0+ :imm12 0))
                           (rec-mov exp +rv64-a0+))
                       (let ((again *rec-pos*) (differ 0))
                         (declare (type u32 again differ))
                         (if (= wc 2)
                             (rv64-atomic-ll 32 +rv64-ip1+ +rv64-ip0+)
                             (rv64-atomic-ll 64 +rv64-ip1+ +rv64-ip0+))
                         (setq differ (rec-rv64-branch-ne +rv64-ip1+ exp))
                         (if (= wc 2)
                             (rv64-atomic-sc 32 +rv64-a0+ val +rv64-ip0+)
                             (rv64-atomic-sc 64 +rv64-a0+ val +rv64-ip0+))
                         (rec-rv64 (rv64-branch bne +rv64-a0+ +rv64-zr+ (wrap 64 (- again *rec-pos*))))
                         (rec-patch-rel32 differ))
                       (rec-temp-free exp +no-reg+)))
                    ((= wc 2) (rv64-atomic-amo-dispatch op 32 val +rv64-ip0+ +rv64-ip1+))
                    (t (rv64-atomic-amo-dispatch op 64 val +rv64-ip0+ +rv64-ip1+)))
              (when (= wc 2) (rv64-narrow +rv64-ip1+ +rv64-ip1+ 32))
              (rec-store-gpr rd +rv64-ip1+)))
        (rec-temp-free val +no-reg+)))
  nil)

;;; ---- hcall FP marshaling, narrow return extension, and DEFABI C-to-CBC thunk -----------------------

(defun rec-rv64-aot-fp-ctx (load double f g)
  "FLW/FLD or FSD of F<F> at guest register G's slot in the state"
  (declare (type u8 load double f) (type u16 g))
  (let* ((off (rec-gpr-off g)) (c (rec-reg :context)) (base c) (disp off))
    (declare (type u32 off disp) (type u8 c base))
    (when (>= off 2048)
      (rec-mov-imm +rv64-ip0+ off)
      (rec-rv64-add +rv64-ip0+ c +rv64-ip0+)
      (setq base +rv64-ip0+ disp 0))
    (rec-rv64 (if (= load 1)
                  (if (= double 1) (rv64w fld :fd f :rs1 base :imm12 disp)
                      (rv64w flw :fd f :rs1 base :imm12 disp))
                  (rv64-fstore fsd f base disp))))
  nil)

(defun rec-aot-hcall-fp-arg (double v g)
  "load float (DOUBLE 0) or double (DOUBLE 1) argument V from guest register G (DEFABI :args :float)"
  (declare (type u8 double v) (type u16 g))
  (rec-rv64-aot-fp-ctx 1 double (+ +rv64-fa0+ v) g))

(defun rec-aot-hcall-ret-fp (double g)
  "store float (DOUBLE 0) or double (DOUBLE 1) return value into guest register G (DEFABI :results :float)"
  (declare (type u8 double) (type u16 g))
  (if (= double 1)
      (rec-rv64-aot-fp-ctx 0 1 +rv64-fret0+ g)
      (progn (rec-rv64 (rv64w fmv.x.w :rd +rv64-ret0+ :fs1 +rv64-fret0+))
             (rv64-narrow +rv64-ret0+ +rv64-ret0+ 32)
             (rec-store-gpr g +rv64-ret0+)))
  nil)

(defun rec-aot-extend-ret (kind)
  "extend narrow integer return in +rv64-ret0+ to 64 bits: KIND 0=s8 1=u8 2=s16 3=u16 4=s32 5=u32"
  (declare (type u8 kind))
  (case kind
    (0 (rec-rv64-slli +rv64-ret0+ +rv64-ret0+ 56) (rec-rv64-srai +rv64-ret0+ +rv64-ret0+ 56))
    (1 (rec-rv64 (rv64w andi :rd +rv64-ret0+ :rs1 +rv64-ret0+ :imm12 #xFF)))
    (2 (rec-rv64-slli +rv64-ret0+ +rv64-ret0+ 48) (rec-rv64-srai +rv64-ret0+ +rv64-ret0+ 48))
    (3 (rv64-narrow +rv64-ret0+ +rv64-ret0+ 16))
    (4 (rec-rv64 (rv64w addiw :rd +rv64-ret0+ :rs1 +rv64-ret0+ :imm12 0)))
    (5 (rv64-narrow +rv64-ret0+ +rv64-ret0+ 32)))
  nil)

(defmacro define-rv64-aot-thunk ()
  "derive REC-AOT-EMIT-THUNK from DEFABI via core:plan-thunk-frame (no hardcoded arg register lists or offsets)"
  (let* ((tf (plan-thunk-frame (abi-of-host :rv64) :max-int 6 :max-float 8 :save-base 16))
         (sp (getf tf :sp)) (ra (getf tf :link)) (fb (getf tf :frame-bytes))
         (a0 (getf tf :call-arg0)) (a1 (getf tf :call-arg1))
         (ri (getf tf :ret-int)) (rf (getf tf :ret-float)) (sbase (getf tf :save-base)))
    `(defun rec-aot-emit-thunk ()
       "emit the RV64 LP64D C-to-CBC thunk into *rec-code* derived from core:plan-thunk-frame"
       (setq *rec-pos* 0 *rec-aot-nrel* 0)
       (rec-rv64-add-sp ,(- fb))
       (rec-rv64-base-mem 8 0 ,ra ,sp 0)
       ,@(loop for (r . off) in (getf tf :int-slots) collect `(rec-rv64-base-mem 8 0 ,r ,sp ,off))
       ,@(loop for (r . off) in (getf tf :float-slots) collect `(rec-rv64 (rv64-fstore fsd ,r ,sp ,off)))
       (rec-rv64-aot-addr ,a0 0)
       (rec-rv64 (rv64w addi :rd ,a1 :rs1 ,sp :imm12 ,sbase))
       (rec-rv64-call-aot 0 0)
       (rec-rv64 (rv64w fmv.d.x :fd ,rf :rs1 ,ri))
       (rec-rv64-base-mem 8 1 ,ra ,sp 0)
       (rec-rv64-add-sp ,fb)
       (rec-rv64-ret)
       nil)))
(define-rv64-aot-thunk)
