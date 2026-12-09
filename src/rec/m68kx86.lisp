;;;; m68kx86.lisp - the 68000 on x86-64: emitters and block hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The glue of the Motorola 68000 (src/isa/m68k, model m68000) on x86-64,
;;;; with its register map (m68kx86m.lisp) and the machine's file (md.lisp,
;;;; loaded after this). Emitters come from the SAT-proved isel plans
;;;; (src/isel/m68kx86.lisp, M68K-X86-TILINGS).
;;;;
;;;; Every native plan in M68K-X86-TILINGS is of a single-word (2-byte)
;;;; instruction with no data bus access: a register or short-branch
;;;; instruction, or one with a general operand in a register mode (Dn,
;;;; An), its plans guarded by the mode. An instruction that no plan takes
;;;; (REC-NATIVE-P: none, or no guard holds, as for a memory mode) ends its
;;;; block after running through the interpreter entry (REC-STEP), so
;;;; variable-length extension words and effective-address bus accesses
;;;; are always handled with exact semantics and exact bus-cycle timing.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.m68k :rec))

(define-rec-emitters :m68k :isa isa.m68k::m68000 :prefix rec
  :decode isa.m68k::m68000-decode :plans (m68k-x86-tilings) :native-p t)

(defmacro define-m68k-block-preds ()
  (let ((branch-idx (insn-index (find-insn 'isa.m68k::m68000 'isa.m68k::bras.rel))))
    `(defun rec-ends-block-p (insn)
       "true when INSN ends a block: one that no plan takes (which may have
        extension words or bus accesses) or a native branch (BRA.S)"
       (declare (type u32 insn))
       (or (= (isa.m68k::m68000-decode insn) ,branch-idx) (not (rec-native-p insn))))))

(define-m68k-block-preds)

(defun rec-insn-bytes (insn)
  "bytes of INSN in a block: 2 for every native instruction (a non-native
   instruction always ends the block)"
  (declare (type u32 insn) (ignore insn))
  2)

(defun rec-block-begin (key)
  (declare (type u64 key) (ignore key))
  (rec-begin)
  nil)

(defun rec-delay-branch-p (at insn)
  (declare (type u64 at) (type u32 insn) (ignore at insn))
  nil)

(defun rec-hook-p (insn)
  (declare (type u32 insn) (ignore insn))
  nil)

(defun rec-outside-p (insn)
  (declare (type u32 insn) (ignore insn))
  nil)

(defun rec-count-one (insn)
  (declare (type u32 insn))
  (rec-native insn nil)
  nil)

(defun rec-emit-one (at i insn)
  "INSN at AT, the block's I-th: native, or through the interpreter -> true when native"
  (declare (type u64 at) (type u32 i insn))
  (if (rec-native insn t)
      t
      (progn (rec-emit-fallback at i insn)
             nil)))

(defun rec-insn-done (insn fallback)
  (declare (type u32 insn fallback) (ignore insn fallback))
  nil)

(defun rec-block-end-sync (at)
  (declare (type u64 at) (ignore at))
  nil)

(defun rec-block-counted (n)
  "the block's instructions after its first pass (block.lisp): all N, none counted from the last"
  (declare (type u32 n))
  n)

(defun rec-block-end-pc (at)
  (declare (type u64 at) (ignore at))
  nil)
