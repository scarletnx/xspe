;;;; types.lisp - the scalar types every machine description uses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ctil lowers (unsigned-byte N) / (signed-byte N) to the narrowest C
;;;; integer that holds them, single-float to float and double-float to double.

(in-package :core)

(deftype u1 () '(unsigned-byte 1))
(deftype u2 () '(unsigned-byte 2))
(deftype u3 () '(unsigned-byte 3))
(deftype u4 () '(unsigned-byte 4))
(deftype u5 () '(unsigned-byte 5))
(deftype u6 () '(unsigned-byte 6))
(deftype u7 () '(unsigned-byte 7))
(deftype u8 () '(unsigned-byte 8))
(deftype u16 () '(unsigned-byte 16))
(deftype u24 () '(unsigned-byte 24))
(deftype u32 () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))
(deftype u128 () '(unsigned-byte 128))
(deftype s8 () '(signed-byte 8))
(deftype s16 () '(signed-byte 16))
(deftype s32 () '(signed-byte 32))
(deftype s64 () '(signed-byte 64))
(deftype f32 () 'single-float)
(deftype f64 () 'double-float)

;; Native host word width for DEFHOST/DEFOS-CALL lowering (default 64; overridden by ctil --word-bits N
;; or CORE:DEFINE-HOST-WORD-BITS for 32-bit i486/DOS, 24-bit S/370, 16-bit 6502, or 60-bit CDC hosts).
;; Under ECL / reference evaluation UWORD and SWORD hold up to 64 bits; ctil lowers them to the active
;; target word width.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *ctil-host-word-bits* 64
    "Default native host word width in bits for DEFHOST/DEFOS-CALL lowering (8..64).")

  (export '(*pure-ops* *effect-ops* declare-pure declare-effect pure-op-p effect-op-p))

  (defvar *pure-ops* (make-hash-table :test 'eq)
    "Operators explicitly declared pure (referentially transparent functions of their arguments alone):
     safe to constant-fold at translation time. Any operator absent here is treated as non-static (fail-safe).")

  (defvar *effect-ops* (make-hash-table :test 'eq)
    "Operators explicitly declared effectful (memory writes, atomics, barriers, traps, control transfer):
     never constant-folded, never CSE'd, and never dropped as dead code.")

  (defun register-pure-op (sym)
    (remhash sym *effect-ops*)
    (setf (gethash sym *pure-ops*) t)
    sym)

  (defun register-effect-op (sym)
    (remhash sym *pure-ops*)
    (setf (gethash sym *effect-ops*) t)
    sym)

  (defun pure-op-p (op)
    "T iff OP is explicitly declared pure (no state/lane/memory reads or side effects). Default: NIL (fail-safe)."
    (and (symbolp op) (gethash op *pure-ops*) t))

  (defun effect-op-p (op)
    "T iff OP is explicitly declared effectful (memory write, atomic, barrier, trap, control transfer)."
    (and (symbolp op)
         (or (gethash op *effect-ops*)
             (and (boundp '*effectful-vocabulary*)
                  (member (symbol-name op) *effectful-vocabulary* :test #'string=)))
         t))

  ;; Standard Common Lisp pure value operators (no mutable state/array/table reads, no I/O, no side effects)
  (dolist (s '(+ - * / 1+ 1- abs min max mod rem floor ceiling truncate round
               ffloor fceiling ftruncate fround gcd lcm expt isqrt ash signum
               logand logior logxor lognot logandc1 logandc2 logorc1 logorc2
               lognand lognor logeqv logtest logbitp logcount integer-length
               byte byte-size byte-position ldb ldb-test dpb deposit-field mask-field boole
               = /= < <= > >= zerop plusp minusp evenp oddp not and or eq eql equal equalp null
               list cons car cdr first second third fourth fifth nth length nthcdr last reverse
               values identity float rational coerce))
    (register-pure-op s))
  (register-effect-op 'error))

(defmacro declare-pure (&rest syms)
  "Declare SYMS as pure value operators (safe to constant-fold on static arguments)."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dolist (s ',syms) (register-pure-op s))))

(defmacro declare-effect (&rest syms)
  "Declare SYMS as effectful operators (never constant-folded, CSE'd, or DCE'd)."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dolist (s ',syms) (register-effect-op s))))

(deftype uword () '(unsigned-byte 64))
(deftype sword () '(signed-byte 64))
