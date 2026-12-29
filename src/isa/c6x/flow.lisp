;;;; flow.lisp - TI TMS320C6000 branches, calls, NOP, IDLE and software exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A branch takes effect five execute packets after its own [TIC6X-CPU]: it leaves its
;;;; target in the slot of that cycle and the step (exec.lisp) goes there. A displacement
;;;; counts words from the start of the fetch packet that holds the instruction, and BNOP's
;;;; counts halfwords when that packet has a compact header.

(in-package :isa.c6x)

(defc6xfn pc-rel ((disp (signed-byte 64)) (shift (unsigned-byte 32)))
  (wrap 32 (+ (logand (c6x-pc cpu) #xFFFFFFE0) (wrap 32 (ash disp shift)))))

(defconstant +br-plain+ 1)
(defconstant +br-irp+   2)
(defconstant +br-nrp+   3)

(defun c6x-branch (cpu target kind)
  "Go to TARGET when the five delay slots are over; KIND says which context returns then."
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) target kind))
  (let ((slot (logand (+ (c6x-cycle cpu) 6) 7)))
    (setf (aref (c6x-br-on cpu) slot) kind
          (aref (c6x-br-pc cpu) slot) target)
    0))

(defmacro stall-cycles (n)
  "N cycles without a new packet follow this one."
  `(setf (c6x-stall cpu) (max (c6x-stall cpu) ,n)))

(defmacro supervisor-only (&body body)
  "BODY, which C64x+ refuses in User mode [TIC6X-CPU] 8.2.4.3."
  `(progn
     (feature-case (:c64xp (when (= (ldb (byte 2 6) (reg cr +cr-tsr+)) 1) (raise :privilege))) (t nil))
     ,@body))

(defc6x b.s (:doc "b.S disp21")
  (c6x-branch cpu (mcall pc-rel (sext 21 cst) 2) +br-plain+))
(defc6x b.s.2 (:doc "b.S2 xsrc2 (indirect branch)")
  (c6x-branch cpu (rf (xside 1 x) src2) +br-plain+))
(defc6x b.s.3 (:doc "b.S2 IRP (return from maskable interrupt)")
  (supervisor-only (c6x-branch cpu (reg cr +cr-irp+) +br-irp+)))
(defc6x b.s.4 (:doc "b.S2 NRP (return from NMI / exception)")
  (supervisor-only (c6x-branch cpu (reg cr +cr-nrp+) +br-nrp+)))

;; The NOP cycles of BNOP pass whether or not its condition holds.
(defc6x bnop.s (:doc "bnop.S disp12, ucst3" :always (stall-cycles src1))
  (c6x-branch cpu (mcall pc-rel (sext 12 src2) (if (= (c6x-half cpu) 1) 1 2)) +br-plain+))
(defc6x bnop.s.2 (:doc "bnop.S2 xsrc2, ucst3" :always (stall-cycles src1))
  (c6x-branch cpu (rf (xside 1 x) src2) +br-plain+))

(defc6x bdec.s (:doc "bdec.S disp10, dst (branch and decrement while dst >= 0)")
  (let ((v (rf s dst)))
    (when (>= (sext 32 v) 0)
      (set-rf0! s dst (wrap 32 (- v 1)))
      (c6x-branch cpu (mcall pc-rel (sext 10 src) 2) +br-plain+))))
(defc6x bpos.s (:doc "bpos.S disp10, dst (branch if dst >= 0)")
  (when (>= (sext 32 (rf s dst)) 0)
    (c6x-branch cpu (mcall pc-rel (sext 10 src) 2) +br-plain+)))

(defc6x callp.s (:doc "callp.S disp21, A3/B3 (return to the next packet; the delay slots are nops)")
  (set-rf0! s 3 (c6x-npc cpu))
  (stall-cycles 5)
  (c6x-branch cpu (mcall pc-rel (sext 21 cst) 2) +br-plain+))

;;; ---- NOP & IDLE ----

(defc6x nop.nfu (:doc "nop count (OP + 1 cycles)"
                 :always (progn (when (> op 8) (raise :illegal)) (stall-cycles op))))
(defc6x idle.nfu (:doc "idle (nop until an interrupt, or a pending branch, ends it)")
  (supervisor-only (setf (c6x-idle cpu) 1)))

;;; ---- Interrupt enable/disable & software exceptions (C64x+) ----

(defmacro set-tsr-gie! (gie sgie)
  "GIE and SGIE of TSR; the commit keeps CSR.GIE, the same bit, equal."
  `(let ((tsr (reg cr +cr-tsr+)))
     (c6x-set-cr cpu +cr-tsr+ (logior (logand tsr #xFFFFFFFC) ,gie (ash ,sgie 1)) 0)))
(defc6x dint.nfu (:doc "dint (SGIE <- GIE, GIE <- 0)")
  (set-tsr-gie! 0 (logand (reg cr +cr-tsr+) 1)))
(defc6x rint.nfu (:doc "rint (GIE <- SGIE, SGIE <- 0)")
  (set-tsr-gie! (ldb (byte 1 1) (reg cr +cr-tsr+)) 0))

(defc6x swe.nfu (:doc "swe (software exception)") (raise :swe))
(defc6x swenr.nfu (:doc "swenr (software exception, no return)") (raise :swenr))
