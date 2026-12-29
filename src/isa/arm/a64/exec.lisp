;;;; exec.lisp - A64 as a guest: the executor, decoder, step and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; el0: the step runs the instruction at the pc; one that raises leaves
;;;; its kind in A64-EXC for the machine, the pc on it.
;;;;
;;;; a57 (el.lisp, mmu.lisp): a step is, in this order, nothing while the
;;;; core waits in WFI or WFE and nothing wakes it (A64-WAKE); else an
;;;; interrupt pending and unmasked, taken (A64-TAKE-INTERRUPT); else the
;;;; Illegal State exception when PSTATE.IL is set (AArch64.CheckIllegalState);
;;;; else the fetch (a PC alignment fault or an Instruction Abort is taken);
;;;; for a SIMD&FP instruction that CPACR_EL1, CPTR_EL2 or CPTR_EL3 disables,
;;;; the trap (EC #x07); else the instruction, whose exception, if it raises one, is taken
;;;; (A64-TAKE-RAISED). So A64-EXC is 0 after a step, but for a refusal
;;;; (+EXC-REFUSED+, A64-REFUSED), which stops A64-RUN.

(in-package :isa.a64)

(defun a64-illegal (cpu insn)
  (declare (type a64 cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (a64)
    (feature-case
      (:el3 (block a64-sem (raise :illegal) 0))
      (t (raise :illegal)))))

(define-executor a64-execute a64 :illegal a64-illegal)

;; a57: the word is a SIMD&FP instruction, by the A64 encoding's top level
;; ([SAILARM]'s decode tree, op0 = bits 28-25): x111 data processing of
;; SIMD&FP, or x1x0 a load or store with V (bit 26) set -> 1 or 0
(defmacro a64-fp-insn (insn)
  `(let ((op0 (bit-field ,insn 25 4)))
     (if (or (= (logand op0 7) 7) (and (= (logand op0 5) 4) (= (bit-at ,insn 26) 1))) 1 0)))
(define-decoder a64-decode a64)

(defun a64-step (cpu)
  (declare (type a64 cpu))
  (with-isa (a64)
    (feature-case
      (:el3
       (block step
         (when (and (/= (a64-wait cpu) 0) (= (a64-wake cpu) 0)) (return-from step nil))
         (when (= (a64-take-interrupt cpu) 1) (return-from step nil))
         (when (= (bit-at (a64-pstate cpu) 20) 1)
           (a64-take cpu (a64-route-low cpu) 0 +ec-illegal-state+ 0 0 0 (a64-pc cpu))
           (return-from step nil))
         (let ((insn (a64-fetch cpu (a64-pc cpu))))
           (if (/= (a64-exc cpu) 0)
               (a64-take-raised cpu 0)
               (let ((tel (if (= (a64-fp-insn insn) 1) (a64-fp-trap cpu) 0)))
                 (if (and (/= tel 0) (>= (a64-decode insn) 0))
                     ;; AArch64.CheckFPAdvSIMDEnabled, first in every SIMD&FP instruction
                     (a64-take cpu tel 0 +ec-fp+ #x1E00000 0 0 (a64-pc cpu))
                     (progn
                       (setf (a64-unpriv cpu) 0)
                       (step-begin)
                       (a64-execute cpu insn)
                       (if (= (a64-exc cpu) 0) (step-end) (a64-take-raised cpu insn)))))))))
      (t
       (let ((insn (mem 32 (a64-pc cpu))))
         (step-begin)
         (a64-execute cpu insn)
         (when (= (a64-exc cpu) 0) (step-end)))))))

;; a57: the word may be anything but one that a machine or another core has a part in. Left to A64-STEP by their
;; encoding ([SAILARM]): exception generation and the system instructions (bits 31-24 D4h, D5h; a NOP is none), ERET and
;; DRPS, and the exclusives with the acquires and releases (bits 29-24 001000)
;; This is ARMv8.0's, the A57's: a model with LSE, RCPC or LOR has more that order memory, not named here
(defmacro a64-plain-insn-p (insn)
  `(not (or (and (= (logand ,insn #xFE000000) #xD4000000) (/= ,insn #xD503201F))
            (= (logand ,insn #xFFDFFFFF) #xD69F03E0)
            (= (logand ,insn #x3F000000) #x08000000))))

(defun a64-run-plain (cpu most)
  "a57: up to MOST instructions that touch the core's registers and plain memory alone (the L0 page caches'), so that
   nothing changes that the machine or another core looks at, but memory -> how many. The one it stops at is as if not
   begun, and may be any: A64-STEP is next. The same state as A64-STEP makes. 0 in the other models"
  (declare (type a64 cpu) (type (unsigned-byte 32) most))
  (with-isa (a64)
    (feature-case
      (:mmu
       (let ((ran 0) (on 1) (fp 0))         ; FP 1: the SIMD&FP instructions are not disabled
         (declare (type (unsigned-byte 32) ran on fp))
         (when (or (/= (logior (a64-wait cpu) (a64-exc cpu) (a64-irq cpu) (a64-fiq cpu) (a64-serror cpu)) 0)
                   (/= (logand (aref (a64-sr cpu) +sr-hcr-el2+) #x38) 0)
                   (= (bit-at (a64-pstate cpu) 20) 1))
           (return-from a64-run-plain 0))
         (setq *a64-plain* 1)
         (loop while (and (= on 1) (< ran most)) do
           (let ((insn (a64-fetch cpu (a64-pc cpu))))
             (setq on 0)
             (when (and (= (a64-exc cpu) 0) (a64-plain-insn-p insn)
                        (or (= fp 1) (= (a64-fp-insn insn) 0)
                            (when (= (a64-fp-trap cpu) 0) (setq fp 1) t)))
               (setf (a64-unpriv cpu) 0)
               (step-begin)
               (a64-execute cpu insn)
               (when (= (a64-exc cpu) 0)
                 (step-end)
                 (setq ran (+ ran 1) on 1)))))
         (setf (a64-exc cpu) 0 (a64-refused cpu) 0)
         (setq *a64-plain* 0)
         ran))
      (t 0))))

;; a57: what a recompiler asks before a block (src/rec/a57.lisp)
(defmacro define-a57-plain-p ()
  (when (a64-has :el3)
    '(progn
       (declaim (inline a64-plain-p))
       (defun a64-plain-p (cpu)
         "1 when A64-STEP would go straight to the fetch and find the word in the core's L0 fetch page, in RAM: it does
          not wait, no interrupt is pending (one that is masked counts too), PSTATE.IL is clear. Else 0, and a step says
          which. Asks only: it changes nothing"
         (declare (type a64 cpu))
         (let* ((pc (a64-pc cpu))
                (idx (logior (ash (a64-core-slot cpu) 6) (logand (ash pc -12) 63))))
           (declare (type u64 pc) (type u32 idx))
           (if (and (= (logior (a64-wait cpu) (a64-exc cpu) (a64-irq cpu) (a64-fiq cpu) (a64-serror cpu)) 0)
                    (= (logand (aref (a64-sr cpu) +sr-hcr-el2+) #x38) 0)
                    (= (bit-at (a64-pstate cpu) 20) 0)
                    (= (logand pc 3) 0)
                    (= (aref *a64-fetch-tag* idx)
                       (logior (logand pc #xFFFFFFFFFFFFF000) (ash (a64-el cpu) 2) 1))
                    (/= (bit-at (aref *a64-fetch-pa* idx) 49) 0))
               1
               0)))
       (declaim (notinline a64-fetch-ready))
       (defun a64-fetch-ready (cpu)
         "A64-PLAIN-P, for a pc that may have left the core's L0 fetch page: the page is looked up first, as the step's
          fetch does it. A fault or a page that is no plain memory is not taken here: 0, and the step finds it again"
         (declare (type a64 cpu))
         (let* ((pc (a64-pc cpu))
                (idx (logior (ash (a64-core-slot cpu) 6) (logand (ash pc -12) 63))))
           (declare (type u64 pc) (type u32 idx))
           (if (and (= (logior (a64-wait cpu) (a64-exc cpu) (a64-irq cpu) (a64-fiq cpu) (a64-serror cpu)) 0)
                    (= (logand (aref (a64-sr cpu) +sr-hcr-el2+) #x38) 0)
                    (= (bit-at (a64-pstate cpu) 20) 0)
                    (= (logand pc 3) 0)
                    (/= (aref *a64-fetch-tag* idx)
                        (logior (logand pc #xFFFFFFFFFFFFF000) (ash (a64-el cpu) 2) 1)))
               (progn
                 (setq *a64-plain* 2)
                 (a64-fetch cpu pc)
                 (setq *a64-plain* 0)
                 (setf (a64-exc cpu) 0 (a64-refused cpu) 0)
                 (a64-plain-p cpu))
               0)))
       (declaim (inline a64-fetch-page))
       (defun a64-fetch-page (cpu)
         "the physical page of the core's L0 fetch page, with NS in bit 48"
         (declare (type a64 cpu))
         (let ((idx (logior (ash (a64-core-slot cpu) 6) (logand (ash (a64-pc cpu) -12) 63))))
           (declare (type u32 idx))
           (logand (aref *a64-fetch-pa* idx) #x1FFFFFFFFF000)))
       (declaim (notinline a64-block))
       (defun a64-block (cpu budget)
         "run up to BUDGET instructions of CPU that a recompiler has as one block -> how many ran; 0: none, step"
         (declare (type a64 cpu) (type u32 budget) (ignorable cpu budget))
         0))))
(define-a57-plain-p)

;; step until pc = STOP, an exception (in a57: a refusal), or MAX steps; -> the steps run
(defun a64-run (cpu stop max)
  (declare (type a64 cpu) (type (unsigned-byte 64) stop) (type (unsigned-byte 32) max))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop
      (when (or (= (a64-pc cpu) stop) (/= (a64-exc cpu) 0) (>= n max)) (return n))
      (a64-step cpu)
      (setq n (+ n 1)))))
