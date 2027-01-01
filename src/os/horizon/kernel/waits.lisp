;;;; waits.lisp - Horizon EL0 A64 loop that only waits: one turn run and proved, the others of the slice counted.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest thread in deterministic mode often spins reading CNTPCT_EL0 / CNTVCT_EL0 or a RAM flag
;;;; until a deadline or another thread wakes. Within one deterministic slice (BUDGET <= *SCHED-QUANTUM*,
;;;; capped by the next deadline in src/core/sched/run.lisp), no other thread runs and the virtual
;;;; clock (*SCHED-STEPS*) does not advance until OS-STEP returns, so every read of RAM and of
;;;; CNTPCT_EL0 / CNTVCT_EL0 returns the same value for the whole slice.
;;;;
;;;; One turn of the loop is run and proved to change nothing outside the compared registers
;;;; (core/waitturn.lisp), and the remaining whole turns up to BUDGET are counted at once: bit-for-bit
;;;; identical to running every instruction, without spinning billions of turns. Never active in host
;;;; threads mode (SCHED-HOST-MODE-P), where other threads and the host counter advance concurrently.

(in-package :os.horizon.kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun horizon-a64-expanded (form)
    "FORM with ISA.A64's own macros, FEATURE-CASE, INSN-PC, MODEL-VALUE, MODEL-HAS and ONES expanded for A64,
     keeping BRANCH-TO and register/memory primitives (core/waitturn.lisp)"
    (let ((*isa-context* 'isa.a64::a64) (pkg (find-package :isa.a64)))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote) (cdr (last x))) x)
                       ((member (car x) '(let let*))
                        (list* (car x)
                               (mapcar (lambda (b) (if (consp b) (list (first b) (walk (second b))) b))
                                       (second x))
                               (mapcar #'walk (cddr x))))
                       ((or (member (car x) '(feature-case insn-pc model-value model-has ones))
                            (and (symbolp (car x)) (eq (symbol-package (car x)) pkg)
                                 (not (eq (car x) 'branch-to)) (macro-function (car x))))
                        (walk (macroexpand-1 x)))
                       (t (mapcar #'walk x)))))
        (walk form)))))

;; Pure A64 instructions, memory loads, counter reads (constant within a deterministic slice), and
;; barriers (no-op on single-threaded deterministic execution). Stores, exclusives, FP/SIMD and SYS
;; instructions are refused automatically by DEFINE-WAIT-INSNS.
(define-wait-insns horizon-a64-waits-p isa.a64::a64 :files (gpr nzcv tpidr tpidrro)
  :decode isa.a64::a64-decode :expand horizon-a64-expanded
  :calls (integer-length isa.a64::a64-read-counter isa.a64::a64-counter isa.a64::a64-counter-after core::order-accesses))

(defun horizon-wait-word (cpu)
  "aligned 32-bit A64 instruction at CPU's pc when mapped; #xFFFFFFFF (illegal) elsewhere"
  (declare (type a64 cpu))
  (let ((pc (a64-pc cpu)))
    (declare (type u64 pc))
    (if (and (/= pc 0) (= (logand pc 3) 0) (vm-mapped pc 4))
        (wr32 pc)
        #xFFFFFFFF)))

(define-wait-turn horizon-wait-turn (cpu a64) isa.a64::a64 :files (gpr nzcv tpidr tpidrro)
  :slots ((a64-npc cpu))
  :pc (a64-pc cpu) :fetch (horizon-wait-word cpu) :insns horizon-a64-waits-p
  :step (a64-step cpu) :stop (or (/= (a64-exc cpu) 0) (= (a64-pc cpu) 0))
  :most 128)

(declaim (type u8 *idle-skip* *k-wait-hint*)
         (type (simple-array u8 (256)) *k-wait-active*)
         (type u64 *idle-skips* *idle-insns*))
(defparameter *idle-skip* 1 "1: a waiting loop's turns up to the slice's end are counted at once (--no-idle-skip: 0)")
(defparameter *k-wait-hint* 0 "1: CNTPCT_EL0/CNTVCT_EL0 was read outside a proof in deterministic mode")
(defparameter *k-wait-active* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
  "per-thread-slot flag: 1 when the slot's previous slice proved a waiting loop")
(defparameter *idle-skips* 0 "slices in which waiting turns were counted")
(defparameter *idle-insns* 0 "the waiting instructions counted without running")
;; how a loop is run, not what the machine is: in no save state
(define-run-variables *idle-skip* *k-wait-hint* *k-wait-active* *idle-skips* *idle-insns*)

(declaim (inline horizon-wait-pc-key))
(defun horizon-wait-pc-key (pc)
  "32-bit key for WAIT-PLACE-WORTH-P / WAIT-PLACE-ENDED from a 64-bit A64 PC"
  (declare (type u64 pc))
  (wrap 32 (logxor pc (ash pc -32))))

(defun os-wait-note-counter ()
  "note a deterministic-mode counter read outside a wait-turn proof so the next slice tries a proof"
  (when (= *wait-proving* 0) (setq *k-wait-hint* 1))
  nil)

(defun os-wait-reset ()
  "clear Horizon wait-turn hints and per-slot active flags on kernel reset"
  (setq *k-wait-hint* 0 *idle-skips* 0 *idle-insns* 0)
  (dotimes (i 256) (setf (aref *k-wait-active* i) 0))
  nil)

(defun os-wait-try (slot cpu budget)
  "at the start of a deterministic A64 slice of BUDGET instructions: prove one turn of a waiting loop
   and count the remaining whole turns in BUDGET -> instructions run or counted, 0 for none"
  (declare (type u32 slot budget) (type a64 cpu))
  (when (or (sched-host-mode-p) (= *idle-skip* 0) (< budget 8)
            (/= (a64-exc cpu) 0) (= (a64-pc cpu) 0))
    (return-from os-wait-try 0))
  (let ((pck (horizon-wait-pc-key (a64-pc cpu)))
        (active (aref *k-wait-active* slot))
        (hint *k-wait-hint*))
    (declare (type u32 pck) (type u8 active hint))
    (when (= hint 1) (setq *k-wait-hint* 0))
    (unless (or (= active 1)
                (and (= hint 1) (wait-worth-p))
                (wait-place-worth-p pck))
      (return-from os-wait-try 0))
    (let ((ran (horizon-wait-turn cpu budget)))
      (declare (type u32 ran))
      (wait-place-ended pck)
      (if (> *wait-counted* 0)
          (progn
            (setf (aref *k-wait-active* slot) 1)
            (setq *idle-skips* (wrap 64 (+ *idle-skips* 1))
                  *idle-insns* (wrap 64 (+ *idle-insns* *wait-counted*))))
          (setf (aref *k-wait-active* slot) 0))
      ran)))
