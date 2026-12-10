;;;; emita64.lisp - writing a block's A64 code: the host layer of the recompiler on AArch64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What emit.lisp's x86-64 and IA-32 code does, for an A64 host (the PS3's PPU on Android): every word is an
;;;; encoding of src/isa/a64 with its fields filled (A64W: the encoding's fixed bits and each field put at its
;;;; place, worked out when the emitter is compiled), so no form is written twice.
;;;;
;;;; A block is a function uint32_t block(state *cpu, uint8_t *mem), AAPCS64:
;;;;
;;;;   exit:   ldp x27, x28, [sp, #80] ... ldp x29, x30, [sp], #96; ret    <- early exits branch here
;;;;   entry:  stp x29, x30, [sp, #-96]!; stp x19, x20 ... x27, x28        (the callee-saved registers, all
;;;;           mov context, x0; mov membase, x1                             of them: one frame for every block)
;;;;           ldr alias, [context, gpr]  (each hot guest GPR)
;;;;           ... one guest instruction after the other ...
;;;;           str alias, [context, gpr]  (each one written)
;;;;           pc = npc = the next guest address; w0 = instructions run; b exit
;;;;
;;;; The map (src/rec/<guest>a64m.lisp) keeps context and membase in callee-saved registers, so a call into the
;;;; interpreter (a fallback) or the runtime keeps them with no save around it. X16 and X17 (IP0, IP1) are the
;;;; emitter's own: a constant's or a far offset's register, never a temporary; X18 is the platform's (Android's
;;;; shadow call stack) and never written. A branch inside the block is a B or B.cond whose immediate is patched
;;;; once its target is known (REC-PATCH-REL32: the place after the branch word, as x86's rel32 end).
;;;;
;;;; Guest memory is [membase + the 32-bit address]: the runtime's flat reservation (tools/ctil/resolute/unix,
;;;; CTIL_MEM_PTR). Off x86 the runtime keeps a guest's aliases of its own memory in software (CTIL_SOFT_ALIAS:
;;;; host-fmem-alias, the 3DS's and the Xbox's), which such a load would not see; the PS3 makes none.

(in-package :rec)

;;; ---- what the x86 family's vector layer (vec.lisp) gives the neutral code ------------------------------
;;; No 128-bit guest value lives in an A64 register yet: no vector scratch, no aliases, no constant pool. The
;;; neutral emitter and the translator still read these, so they are here with nothing to do.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +rec-nvscratch+ 0 "the vector scratch registers (none on A64 yet)")
  (defconstant +rec-nvalias-extra+ 0 "the extra vector aliases (none)")
  (defconstant +rec-pool-insn+ 0 "the 128-bit constants one instruction's plans may read (none)")
  (defconstant +rec-pool-insn-loads+ 0 "their reads (none)")
  (defconstant +rec-pool-max+ 512 "the pool's room: a block never fills an empty pool"))

(declaim (type u32 *rec-npool* *rec-nfix* *rec-insn-index*))
(defparameter *rec-npool* 0 "the block's 128-bit constants (none on A64)")
(defparameter *rec-nfix* 0 "their reads (none)")
(defparameter *rec-insn-index* 0 "which instruction of its block is being translated (the translator sets it)")

(defun rec-vbegin-block () nil)
(defun rec-need-vtemps (n) (declare (type u8 n) (ignore n)) nil)
(defun rec-vcount (g) (declare (type u16 g) (ignore g)) nil)
(defun rec-choose-vhot () nil)
(defun rec-vload-hot () nil)
(defun rec-vflush-dirty () nil)
(defun rec-pool-flush () nil)

;;; ---- the encoder ------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun a64-enc-insn (name)
    (find-insn 'isa.a64::a64 (intern (symbol-name name) :isa.a64))))

(defmacro a64w (name &rest fields)
  "the 32-bit word of A64 instruction NAME (src/isa/a64) with FIELDS (:field value ...) filled: its fixed bits
   and each value's low bits at the field's place, the places read from the encoding when this is compiled"
  (let* ((i (a64-enc-insn name)) (parts nil))
    (loop for (k v) on fields by #'cddr
          do (let ((f (find (symbol-name k) (insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=)))
               (unless f
                 (error "a64w: ~S has no field ~S (its fields: ~S)" name k (mapcar #'first (insn-fields i))))
               (push `(ash (logand ,v ,(1- (ash 1 (third f)))) ,(second f)) parts)))
    `(logior ,(insn-match i) ,@(nreverse parts))))

(defun rec-a64 (w)
  "append the instruction word W, little-endian"
  (declare (type u64 w))
  (dotimes (k 4) (setf (aref *rec-code* (+ *rec-pos* k)) (ldb (byte 8 (* 8 k)) w)))
  (setq *rec-pos* (+ *rec-pos* 4))
  nil)

(defconstant +a64-zr+ 31 "the zero register's number in a data form (SP's in an address)")
(defconstant +a64-ip0+ 16 "X16: the emitter's own register")
(defconstant +a64-ip1+ 17 "X17: the emitter's second")

;;; ---- moves and constants --------------------------------------------------------------------------

(defun rec-mov (dst src)
  "host register DST = SRC (ORR Xd, XZR, Xm)"
  (declare (type u8 dst src))
  (unless (= dst src)
    (rec-a64 (a64w orr-log-shift-64 :rd dst :rn +a64-zr+ :rm src :shift 0 :imm6 0)))
  nil)

(defun rec-mov-imm (r v)
  "host register R = the 64-bit V: a MOVZ (or a MOVN where more halfwords are all ones than zero) and a MOVK
   for each other halfword it leaves wrong"
  (declare (type u8 r) (type u64 v))
  (let ((zeros 0) (ones 0) (first 1))
    (declare (type u8 zeros ones first))
    (dotimes (k 4)
      (let ((h (ldb (byte 16 (* 16 k)) v)))
        (when (= h 0) (setq zeros (+ zeros 1)))
        (when (= h #xFFFF) (setq ones (+ ones 1)))))
    (if (> ones zeros)
        ;; MOVN: the halfwords start all ones, each that is not is put with MOVK
        (dotimes (k 4)
          (let ((h (ldb (byte 16 (* 16 k)) v)))
            (cond ((= first 1)
                   (if (or (/= h #xFFFF) (= k 3))
                       (progn (rec-a64 (a64w movn-64 :rd r :hw k :imm16 (logxor h #xFFFF))) (setq first 0))
                       nil))
                  ((/= h #xFFFF) (rec-a64 (a64w movk-64 :rd r :hw k :imm16 h))))))
        (dotimes (k 4)
          (let ((h (ldb (byte 16 (* 16 k)) v)))
            (cond ((= first 1)
                   (when (or (/= h 0) (= k 3))
                     (rec-a64 (a64w movz-64 :rd r :hw k :imm16 h))
                     (setq first 0)))
                  ((/= h 0) (rec-a64 (a64w movk-64 :rd r :hw k :imm16 h))))))))
  nil)

;;; ---- the state: [context + offset] ----------------------------------------------------------------

(defun rec-a64-ctx (size load r off)
  "a load (LOAD 1) or store of SIZE bytes (1, 2, 4, 8) of register R at [context + OFF]: the unsigned scaled
   offset form where OFF fits it, else OFF in X16 and the register offset form"
  (declare (type u8 size load r) (type u32 off))
  (let ((c (rec-reg :context)) (scale (case size (1 0) (2 1) (4 2) (t 3))))
    (declare (type u8 c scale))
    (if (and (= (logand off (- size 1)) 0) (< (ash off (- scale)) 4096))
        (let ((imm (ash off (- scale))))
          (rec-a64 (case size
                     (1 (if (= load 1) (a64w ldrb-uimm :rt r :rn c :imm12 imm) (a64w strb-uimm :rt r :rn c :imm12 imm)))
                     (2 (if (= load 1) (a64w ldrh-uimm :rt r :rn c :imm12 imm) (a64w strh-uimm :rt r :rn c :imm12 imm)))
                     (4 (if (= load 1) (a64w ldr-32-uimm :rt r :rn c :imm12 imm) (a64w str-32-uimm :rt r :rn c :imm12 imm)))
                     (t (if (= load 1) (a64w ldr-64-uimm :rt r :rn c :imm12 imm) (a64w str-64-uimm :rt r :rn c :imm12 imm))))))
        (progn
          (rec-mov-imm +a64-ip0+ off)
          ;; option 3 (LSL/UXTX, a 64-bit offset register), S 0: [context + X16]
          (rec-a64 (case size
                     (1 (if (= load 1) (a64w ldrb-reg :rt r :rn c :rm +a64-ip0+ :option 3 :s 0)
                            (a64w strb-reg :rt r :rn c :rm +a64-ip0+ :option 3 :s 0)))
                     (2 (if (= load 1) (a64w ldrh-reg :rt r :rn c :rm +a64-ip0+ :option 3 :s 0)
                            (a64w strh-reg :rt r :rn c :rm +a64-ip0+ :option 3 :s 0)))
                     (4 (if (= load 1) (a64w ldr-32-reg :rt r :rn c :rm +a64-ip0+ :option 3 :s 0)
                            (a64w str-32-reg :rt r :rn c :rm +a64-ip0+ :option 3 :s 0)))
                     (t (if (= load 1) (a64w ldr-64-reg :rt r :rn c :rm +a64-ip0+ :option 3 :s 0)
                            (a64w str-64-reg :rt r :rn c :rm +a64-ip0+ :option 3 :s 0))))))))
  nil)

(defun rec-load-gpr (r g)
  (declare (type u8 r) (type u16 g))
  (rec-a64-ctx *rec-gpr-bytes* 1 r (rec-gpr-off g)))

(defun rec-store-gpr (g r)
  (declare (type u8 r) (type u16 g))
  (rec-a64-ctx *rec-gpr-bytes* 0 r (rec-gpr-off g)))

(defun rec-state-in (off width)
  "a temporary loaded with the WIDTH-bit state slot at OFF, zero-extended (rec-state-in's sizes: a byte, a
   halfword, a word or a doubleword by WIDTH)"
  (declare (type u32 off) (type u8 width))
  (let ((r (rec-temp)))
    (rec-a64-ctx (cond ((> width 32) 8) ((> width 16) 4) ((> width 8) 2) (t 1)) 1 r off)
    r))

(defun rec-state-out (off width r)
  "the WIDTH-bit state slot at OFF = register R's low WIDTH bits, 0 above them in its storage (emit.lisp's
   rec-state-out): a narrower value goes through X16 (UBFM X16, R, #0, #WIDTH-1), so R is left as it is"
  (declare (type u32 off) (type u8 width r))
  (let ((store (cond ((> width 32) 8) ((> width 16) 4) ((> width 8) 2) (t 1))) (v r))
    (declare (type u8 store v))
    (when (< width (* 8 store))
      (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn r :n 1 :immr 0 :imms (- width 1)))
      (setq v +a64-ip0+))
    (rec-a64-ctx store 0 v off))
  (when (= off (rec-npc-off)) (setq *rec-npc-set* 1))
  nil)

(defun rec-state-field-out (off pos width r bit)
  "the WIDTH-bit field at POS of the 32-bit state slot at OFF = register R's low bits (BIT is x86's: R 0 or 1;
   BFI takes the low WIDTH bits either way), the other bits kept: LDR W17, BFI W17, R, then STR. A dead field
   (*REC-DEAD-FIELDS*) is left out, as emit.lisp's"
  (declare (type u32 off) (type u8 pos width r bit) (ignore bit))
  (let ((mask (wrap 32 (ash (- (ash 1 width) 1) pos))))
    (declare (type u64 mask))
    (if (rec-field-dead-p off (wrap 32 mask))
        (setq *rec-field-dead* (+ *rec-field-dead* 1))
        (progn
          (when (= off *rec-track-off*) (setq *rec-field-commits* (+ *rec-field-commits* 1)))
          (rec-a64-ctx 4 1 +a64-ip1+ off)
          ;; BFI W17, Wr, #pos, #width = BFM W17, Wr, #(-pos mod 32), #(width - 1)
          (rec-a64 (a64w bfm-32 :rd +a64-ip1+ :rn r :immr (logand (- 32 pos) 31) :imms (- width 1)))
          (rec-a64-ctx 4 0 +a64-ip1+ off))))
  nil)

(defun rec-store-u64 (off v)
  "[context + OFF] = V, through X16"
  (declare (type u32 off) (type u64 v))
  (rec-mov-imm +a64-ip0+ v)
  ;; X16 may be the offset register of a far store: the value goes through X17 there
  (if (< (ash off -3) 4096)
      (rec-a64-ctx 8 0 +a64-ip0+ off)
      (progn (rec-mov +a64-ip1+ +a64-ip0+) (rec-a64-ctx 8 0 +a64-ip1+ off))))

(defun rec-store-pc (off v)
  "the guest's pc or npc at [context + OFF] = V, at its width"
  (declare (type u32 off) (type u64 v))
  (if (= *rec-pc-bytes* 8)
      (rec-store-u64 off v)
      (progn (rec-mov-imm +a64-ip1+ (wrap 32 v)) (rec-a64-ctx 4 0 +a64-ip1+ off))))

(defun rec-copy-npc-to-pc ()
  "pc = npc in the state (after a native branch, or a call that left the block)"
  (rec-a64-ctx *rec-pc-bytes* 1 +a64-ip1+ (rec-npc-off))
  (rec-a64-ctx *rec-pc-bytes* 0 +a64-ip1+ (rec-pc-off)))

;;; ---- guest memory: [membase + the 32-bit address] ------------------------------------------------

(defun rec-a64-shift7 (left rd rn rm)
  "Xrd = Xrn shifted left (LEFT 1) or right by Xrm's low 7 bits, 0 for 64 or more: LSLV/LSRV into X17 (modulo 64),
   X16 = bit 6 of Xrm minus 1 (0 past 63, all ones below), then AND; RD may be RN or RM, read before it is written"
  (declare (type u8 left rd rn rm))
  (rec-a64 (if (= left 1) (a64w lslv-64 :rd 17 :rn rn :rm rm) (a64w lsrv-64 :rd 17 :rn rn :rm rm)))
  (rec-a64 (a64w ubfm-64 :rd 16 :rn rm :n 1 :immr 6 :imms 6))
  (rec-a64 (a64w sub-addsub-imm-64 :rd 16 :rn 16 :sh 0 :imm12 1))
  (rec-a64 (a64w and-log-shift-64 :rd rd :rn 17 :rm 16 :shift 0 :imm6 0)))

(defun rec-a64-rev16 (dst src)
  "REV16 Wdst, Wsrc: each halfword's two bytes swapped (X17, the emitter's scratch, takes a swapped store's value)"
  (declare (type u8 dst src))
  (rec-a64 (a64w rev16-int-32 :rd dst :rn src)))

(defun rec-a64-mem (load width r addr)
  "a load (LOAD 1, zero-extended) or store of WIDTH bits of register R at guest address register ADDR (its low
   32 bits): [membase, Waddr, UXTW]"
  (declare (type u8 load width r addr))
  (let ((m (rec-reg :membase)))
    (declare (type u8 m))
    ;; option 2: UXTW of a 32-bit offset register, S 0: no scaling
    (rec-a64 (case width
               (8 (if (= load 1) (a64w ldrb-reg :rt r :rn m :rm addr :option 2 :s 0)
                      (a64w strb-reg :rt r :rn m :rm addr :option 2 :s 0)))
               (16 (if (= load 1) (a64w ldrh-reg :rt r :rn m :rm addr :option 2 :s 0)
                       (a64w strh-reg :rt r :rn m :rm addr :option 2 :s 0)))
               (32 (if (= load 1) (a64w ldr-32-reg :rt r :rn m :rm addr :option 2 :s 0)
                       (a64w str-32-reg :rt r :rn m :rm addr :option 2 :s 0)))
               (t (if (= load 1) (a64w ldr-64-reg :rt r :rn m :rm addr :option 2 :s 0)
                      (a64w str-64-reg :rt r :rn m :rm addr :option 2 :s 0))))))
  nil)

;;; ---- branches inside the block -------------------------------------------------------------------

(defun rec-a64-b (target)
  "B to TARGET, an offset in the block"
  (declare (type u32 target))
  (rec-a64 (a64w b-uncond :imm26 (ash (wrap 28 (- target *rec-pos*)) -2))))

(defun rec-emit-jmp (target)
  "a branch to TARGET in the block"
  (declare (type u32 target))
  (rec-a64-b target))

(defun rec-patch-rel32 (at)
  "the branch whose word ends at AT goes to the current position: a B's imm26 (its bits 31-26 000101), else a
   B.cond's, CBZ's or CBNZ's imm19 (bits 23-5)"
  (declare (type u32 at))
  (let* ((p (- at 4))
         (w (logior (aref *rec-code* p) (ash (aref *rec-code* (+ p 1)) 8) (ash (aref *rec-code* (+ p 2)) 16)
                    (ash (aref *rec-code* (+ p 3)) 24)))
         (d (ash (wrap 28 (- *rec-pos* p)) -2)))
    (declare (type u32 p) (type u64 w d))
    (setq w (if (= (ldb (byte 6 26) w) 5)
                (logior (logand w #xFC000000) (logand d #x3FFFFFF))
                (logior (logand w #xFF00001F) (ash (logand d #x7FFFF) 5))))
    (dotimes (k 4) (setf (aref *rec-code* (+ p k)) (ldb (byte 8 (* 8 k)) w))))
  nil)

(defun rec-a64-bcond (cond)
  "B.COND with its target left for REC-PATCH-REL32 -> where it ends"
  (declare (type u8 cond))
  (rec-a64 (a64w b-cond :cond cond :imm19 0))
  *rec-pos*)

;;; ---- the frame ---------------------------------------------------------------------------------------

(defun rec-choose-saved ()
  "the callee-saved registers: every block saves all ten (one frame, 112 bytes: X29 and X30, the ten, and at 96
   a linked block's chain record, its third argument)"
  (setq *rec-npush* 0)
  nil)

(defun rec-emit-pops ()
  "undo the entry's frame: the callee-saved registers and X29, X30 back"
  (rec-a64 (a64w ldp-64-off :rt 27 :rt2 28 :rn +a64-zr+ :imm7 10))
  (rec-a64 (a64w ldp-64-off :rt 25 :rt2 26 :rn +a64-zr+ :imm7 8))
  (rec-a64 (a64w ldp-64-off :rt 23 :rt2 24 :rn +a64-zr+ :imm7 6))
  (rec-a64 (a64w ldp-64-off :rt 21 :rt2 22 :rn +a64-zr+ :imm7 4))
  (rec-a64 (a64w ldp-64-off :rt 19 :rt2 20 :rn +a64-zr+ :imm7 2))
  (rec-a64 (a64w ldp-64-post :rt 29 :rt2 30 :rn +a64-zr+ :imm7 14))
  nil)

(defun rec-emit-epilogue ()
  ;; a linked block returns the instructions of the blocks the chain ran before it too (W0 += the record's total)
  (when (= *rec-chain* 1)
    (rec-a64 (a64w ldr-64-uimm :rt +a64-ip0+ :rn +a64-zr+ :imm12 12))
    (rec-a64 (a64w ldr-32-uimm :rt +a64-ip1+ :rn +a64-ip0+ :imm12 0))
    (rec-a64 (a64w add-addsub-shift-32 :rd 0 :rn 0 :rm +a64-ip1+ :shift 0 :imm6 0)))
  (rec-emit-pops)
  (rec-a64 (a64w ret :rn 30)))

(defun rec-emit-prologue ()
  "-> the entry offset. The exit sequence comes first, so that early exits branch back to a known place"
  (setq *rec-pos* 0 *rec-dirty* 0 *rec-exit* 0 *rec-npc-set* 0 *rec-aot-nrel* 0 *rec-aot-ended* 0)
  (rec-choose-saved)
  (rec-emit-epilogue)
  (let ((entry *rec-pos*))
    ;; stp x29, x30, [sp, #-112]!: imm7 is the offset / 8, signed
    (rec-a64 (a64w stp-64-pre :rt 29 :rt2 30 :rn +a64-zr+ :imm7 (wrap 7 -14)))
    (when (= *rec-chain* 1) (rec-a64 (a64w str-64-uimm :rt 2 :rn +a64-zr+ :imm12 12)))   ; x2: the chain record
    (rec-a64 (a64w stp-64-off :rt 19 :rt2 20 :rn +a64-zr+ :imm7 2))
    (rec-a64 (a64w stp-64-off :rt 21 :rt2 22 :rn +a64-zr+ :imm7 4))
    (rec-a64 (a64w stp-64-off :rt 23 :rt2 24 :rn +a64-zr+ :imm7 6))
    (rec-a64 (a64w stp-64-off :rt 25 :rt2 26 :rn +a64-zr+ :imm7 8))
    (rec-a64 (a64w stp-64-off :rt 27 :rt2 28 :rn +a64-zr+ :imm7 10))
    (rec-mov (rec-reg :context) 0)                        ; x0: the state
    (rec-mov (rec-reg :membase) 1)                        ; x1: guest memory
    (rec-load-hot)
    entry))

(defun rec-emit-end (pc n done &optional (cost n))
  "the block's normal end: store what was written, pc = npc = PC, N run; after a native branch (it set npc),
   pc = npc; DONE true: the guest's glue wrote the pc. A linked block takes COST from its run's budget
   (rec-emit-link)"
  (declare (type u64 pc) (type u32 n cost))
  (rec-flush-dirty)
  (cond (done nil)
        ((= *rec-npc-set* 1) (rec-copy-npc-to-pc))
        (t (rec-store-pc (rec-pc-off) pc)
           (rec-store-pc (rec-npc-off) pc)
           (rec-npc-sync pc)))
  (if (= *rec-chain* 1)
      (rec-emit-link n cost)
      (progn (rec-mov-imm 0 n)
             (rec-emit-epilogue)))
  nil)

;;; ---- links between blocks (hosts.lisp): a linked block's normal exit goes straight on to the next ----------
;;; X15 holds the chain record and X9 the cell, both scratch at a block's end (every alias stored); the record's
;;; fields: total (u32 at 0), left (u32 at 4), the cell returned from (u64 at 8), native (u32 at 16); a cell's:
;;; entry (u64 at 0), guest pc (u64 at 8), length (u32 at 16).

(declaim (type u32 *rec-cell-imm*))
(defparameter *rec-cell-imm* 0 "where the four words that load the cell's address in the block's link end (rec-emit-link)")

(defun rec-a64-imm64-fixed (r v)
  "MOVZ and three MOVKs: R = V in four words whatever V is, so that rec-cell-repatch can rewrite them"
  (declare (type u8 r) (type u64 v))
  (rec-a64 (a64w movz-64 :rd r :hw 0 :imm16 (ldb (byte 16 0) v)))
  (dotimes (k 3) (rec-a64 (a64w movk-64 :rd r :hw (+ k 1) :imm16 (ldb (byte 16 (* 16 (+ k 1))) v)))))

(defun rec-cell-repatch (cell)
  "the block being written names cell CELL in place of the one it was written with (block.lisp): the imm16 of
   the four words before *REC-CELL-IMM*"
  (declare (type u32 cell))
  (let ((a (host-code-link-at cell)))
    (declare (type u64 a))
    (dotimes (k 4)
      (let* ((p (+ (- *rec-cell-imm* 16) (* 4 k)))
             (w (logior (aref *rec-code* p) (ash (aref *rec-code* (+ p 1)) 8) (ash (aref *rec-code* (+ p 2)) 16)
                        (ash (aref *rec-code* (+ p 3)) 24))))
        (declare (type u32 p) (type u64 w))
        (setq w (logior (logand w #xFFE0001F) (ash (ldb (byte 16 (* 16 k)) a) 5)))
        (dotimes (j 4) (setf (aref *rec-code* (+ p j)) (ldb (byte 8 (* 8 j)) w))))))
  nil)

(defun rec-a64-record-add (off v sub)
  "the chain record's u32 at OFF (X15) plus V, or minus it when SUB is 1"
  (declare (type u32 off v) (type u8 sub))
  (rec-a64 (a64w ldr-32-uimm :rt +a64-ip1+ :rn 15 :imm12 (ash off -2)))
  (if (< v 4096)
      (rec-a64 (if (= sub 1) (a64w sub-addsub-imm-32 :rd +a64-ip1+ :rn +a64-ip1+ :sh 0 :imm12 v)
                   (a64w add-addsub-imm-32 :rd +a64-ip1+ :rn +a64-ip1+ :sh 0 :imm12 v)))
      (progn (rec-mov-imm 10 v)
             (rec-a64 (if (= sub 1) (a64w sub-addsub-shift-32 :rd +a64-ip1+ :rn +a64-ip1+ :rm 10 :shift 0 :imm6 0)
                          (a64w add-addsub-shift-32 :rd +a64-ip1+ :rn +a64-ip1+ :rm 10 :shift 0 :imm6 0)))))
  (rec-a64 (a64w str-32-uimm :rt +a64-ip1+ :rn 15 :imm12 (ash off -2))))

(defun rec-emit-link (n cost)
  "a linked block's normal end, its pc stored: N added to the chain's total and COST taken from what is left;
   then straight on to the block its cell names when there is one, the guest's pc is its and its length fits
   in what is left; else return, the cell recorded for the run loop"
  (declare (type u32 n cost))
  (when (= *rec-cell-per-inst* 1) (error "rec-emit-link: no per-instance cells on A64 (the SPU's map links none here)"))
  (rec-a64 (a64w ldr-64-uimm :rt 15 :rn +a64-zr+ :imm12 12))                 ; x15: the chain record
  (rec-a64-record-add 0 n 0)                                                  ; total += n
  (rec-a64-record-add 4 cost 1)                                               ; left -= its cost
  (rec-a64-record-add 16 *rec-native-before* 0)                               ; its native ones
  (rec-a64-imm64-fixed 9 (host-code-link-at *rec-cell-now*))                  ; x9: the cell
  (setq *rec-cell-imm* *rec-pos*)
  (let ((guard 0) (none 0) (short 0) (other 0))
    (declare (type u32 guard none short other))
    (when (>= *rec-chain-guard* 0)                                            ; the guard byte set: back
      (rec-a64-ctx 1 1 10 *rec-chain-guard*)
      (rec-a64 (a64w cbnz-32 :rt 10 :imm19 0))
      (setq guard *rec-pos*))
    (rec-a64 (a64w ldr-64-uimm :rt 10 :rn 9 :imm12 0))                        ; x10: its entry
    (rec-a64 (a64w cbz-64 :rt 10 :imm19 0))
    (setq none *rec-pos*)
    (rec-a64 (a64w ldr-32-uimm :rt 11 :rn 9 :imm12 4))                        ; w11: its length
    (rec-a64 (a64w ldr-32-uimm :rt 12 :rn 15 :imm12 1))                       ; w12: left
    (rec-a64 (a64w subs-addsub-shift-32 :rd +a64-zr+ :rn 12 :rm 11 :shift 0 :imm6 0))
    (setq short (rec-a64-bcond 3))                                            ; left < length (LO)
    (rec-a64 (a64w ldr-64-uimm :rt 11 :rn 9 :imm12 1))                        ; x11: its guest pc
    (if (= *rec-pc-bytes* 8)
        (rec-a64-ctx 8 1 12 (rec-pc-off))
        (rec-a64-ctx 4 1 12 (rec-pc-off)))
    (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn 11 :rm 12 :shift 0 :imm6 0))
    (setq other (rec-a64-bcond 1))                                            ; not the guest's pc (NE)
    ;; the next block's entry takes the state, memory and the chain record where a call would pass them
    (rec-mov 0 (rec-reg :context))
    (rec-mov 1 (rec-reg :membase))
    (rec-mov 2 15)
    (rec-emit-pops)
    (rec-a64 (a64w br :rn 10))
    (rec-patch-rel32 none)
    (unless (= guard 0) (rec-patch-rel32 guard))
    (rec-patch-rel32 short)
    (rec-patch-rel32 other)
    (rec-a64 (a64w str-64-uimm :rt 9 :rn 15 :imm12 1))                        ; the cell, for the run loop
    (rec-mov-imm 0 0)                                                         ; n is in the total
    (rec-emit-jmp *rec-exit*))
  nil)

;;; ---- seeds and traps: the interpreter's way beside the native one ------------------------------------

(defun rec-seed-check (off mask set)
  "the test of a seed: the field's bits of the word at [context + OFF] (MASK), then a branch to the
   interpreter's way where the field is not the seed's (SET 1: all ones) -> where that branch ends"
  (declare (type u32 off mask) (type u8 set))
  (rec-flush-dirty)
  (rec-a64-ctx 4 1 +a64-ip1+ off)
  (rec-mov-imm +a64-ip0+ mask)
  (if (= set 1)
      ;; all ones: (w & mask) == mask; EOR first so a zero means the seed
      (progn (rec-a64 (a64w and-log-shift-32 :rd +a64-ip1+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
             (rec-a64 (a64w subs-addsub-shift-32 :rd +a64-zr+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
             (rec-a64-bcond 1))                           ; b.ne: not the seed
      (progn (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
             (rec-a64-bcond 1))))                         ; b.ne: some bit set

(defun rec-trap-check (r)
  "the test of the trap conditions' value in register R (its low 32 bits): a branch to the interpreter's way
   where it is not 0 -> where that branch ends (CBNZ W)"
  (declare (type u8 r))
  (rec-a64 (a64w cbnz-32 :rt r :imm19 0))
  *rec-pos*)

(defun rec-seed-join (slow insn)
  "after a seeded variant's native code: a branch past the interpreter's way, that way (SLOW lands there),
   and the two joined"
  (declare (type u32 slow) (type u64 insn))
  (rec-flush-dirty)
  (rec-a64 (a64w b-uncond :imm26 0))
  (let ((done *rec-pos*))
    (declare (type u32 done))
    (rec-patch-rel32 slow)
    (rec-emit-fallback *rec-insn-pc* *rec-insn-index* insn)
    (rec-patch-rel32 done))
  nil)

;;; ---- calls ---------------------------------------------------------------------------------------------

(defun rec-insn-arg (insn)
  "the instruction word INSN into X1, a C call's second argument (its 32 bits, or the 64 of a guest whose
   words have 8 bytes)"
  (declare (type u64 insn))
  (rec-mov-imm 1 (if (= *rec-insn-bytes* 8) insn (ldb (byte 32 0) insn))))

(defun rec-emit-entry-call (addr kind)
  "call the runtime entry at ADDR: its address in X16, BLR X16 (no ahead-of-time output on this host)"
  (declare (type u64 addr) (type u8 kind) (ignore kind))
  (rec-mov-imm +a64-ip0+ addr)
  (rec-a64 (a64w blr :rn +a64-ip0+))
  nil)

(defun rec-a64-exit-with (n)
  "leave the block with N instructions run: w0 = N, a branch to the exit sequence"
  (declare (type u32 n))
  (rec-mov-imm 0 n)
  (rec-emit-jmp *rec-exit*))

(defun rec-emit-fallback (pc i insn &optional (step (rec-step-address (ldb (byte 32 0) insn))))
  "guest instruction I of the block (at PC, the word INSN) through the interpreter: the state made exact,
   the guest's step entry for INSN (at STEP) called with the state and the word (and with *rec-step-pos*
   the instructions run before it); a nonzero C bool leaves the block with I + 1 run. Context and membase are
   callee-saved: they survive the call"
  (declare (type u64 pc step insn) (type u32 i))
  (rec-flush-dirty)
  (rec-store-pc (rec-pc-off) pc)
  (if (= *rec-no-sync* 1)
      (setq *rec-no-sync* 0)
      (rec-npc-sync pc))
  (rec-mov 0 (rec-reg :context))                          ; x0: the state
  (rec-insn-arg insn)                                     ; x1: the word
  (when (= *rec-step-pos* 1) (rec-mov-imm 2 i))           ; x2: the run's instructions before it
  (rec-emit-entry-call step 0)
  ;; the result is a C bool in w0's low byte: TST W0, #0xFF (ANDS WZR, W0, #0xFF: N 0, immr 0, imms 7)
  (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn 0 :n 0 :immr 0 :imms 7))
  (let ((cont (rec-a64-bcond 0)))                         ; b.eq: go on
    (declare (type u32 cont))
    (rec-a64-exit-with (+ i 1))
    (rec-patch-rel32 cont))
  ;; the instruction may have written any guest register
  (rec-load-hot)
  nil)

(defun rec-emit-call (addr has-ret exit-off exit-mask nargs a0 a1 a2 a3 a4)
  "a native call to defcall entry ADDR with NARGS scalar arguments in A0..A4: the aliases stored, pc and npc
   set, the state in X0 and the arguments in X1..X5 (put through the stack, as they may sit in those
   registers), the result kept when HAS-RET is 1, the block left when ([context + EXIT-OFF] & EXIT-MASK) /= 0,
   the hot aliases loaded again"
  (declare (type u64 addr) (type u32 exit-off exit-mask) (type u8 has-ret nargs a0 a1 a2 a3 a4))
  (rec-flush-dirty)
  ;; sub sp, sp, #48; the arguments at [sp, 8k]
  (rec-a64 (a64w sub-addsub-imm-64 :rd +a64-zr+ :rn +a64-zr+ :sh 0 :imm12 48))
  (dotimes (k nargs)
    (rec-a64 (a64w str-64-uimm :rt (rec-call-arg-reg k a0 a1 a2 a3 a4) :rn +a64-zr+ :imm12 k)))
  (rec-store-pc (rec-pc-off) *rec-insn-pc*)
  (rec-store-pc (rec-npc-off) (wrap 64 (+ *rec-insn-pc* *rec-insn-bytes*)))
  (when (/= *rec-call-hook-on* 0)
    (rec-mov 0 (rec-reg :context))
    (rec-insn-arg *rec-insn-word*)
    (rec-emit-entry-call *rec-call-hook* 1))
  (dotimes (k nargs)
    (rec-a64 (a64w ldr-64-uimm :rt (+ k 1) :rn +a64-zr+ :imm12 k)))
  (rec-a64 (a64w add-addsub-imm-64 :rd +a64-zr+ :rn +a64-zr+ :sh 0 :imm12 48))
  (rec-mov 0 (rec-reg :context))
  (rec-emit-entry-call addr 1)
  (dotimes (k nargs)
    (rec-temp-free (rec-call-arg-reg k a0 a1 a2 a3 a4) +no-reg+))
  (when (= has-ret 1)
    (let ((res (rec-temp)))
      (declare (type u8 res))
      (rec-mov res 0)
      (setq *rec-call-result* res)))
  (when (/= exit-mask 0)
    (rec-a64-ctx 4 1 +a64-ip1+ exit-off)
    (rec-mov-imm +a64-ip0+ exit-mask)
    (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
    (let ((cont (rec-a64-bcond 0)))                       ; b.eq: nothing to leave for
      (declare (type u32 cont))
      (rec-copy-npc-to-pc)
      (rec-a64-exit-with (+ *rec-insn-index* 1))
      (rec-patch-rel32 cont)))
  (rec-load-hot)
  nil)
