;;;; waits.lisp - a Cortex-A57 loop in CCPLEX that only waits: one turn run and proved, the others counted.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Inside CCPLEX-BURST (ccplex.lisp), one A57 core runs alone for up to MOST instructions within the
;;;; current microsecond: SysCtr0 (SOC-COUNTER) and TIMERUS_CNTR_1US stand still until SOC-ADVANCE,
;;;; and any device MMIO read checks SOC-WAIT-QUIET while *WAIT-PROVING* is 1 (non-quiet registers
;;;; and any store set *WAIT-BROKEN*). One turn of a clock-polling or quiet-register spin loop is run
;;;; and proved to change nothing outside the compared registers (core/waitturn.lisp), and the
;;;; remaining whole turns within MOST are counted at once.

(in-package :sys.nx.ccplex)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ccplex-a57-expanded (form)
    "FORM with ISA.A64's own macros, FEATURE-CASE, INSN-PC, MODEL-VALUE, MODEL-HAS and ONES expanded for A57,
     keeping BRANCH-TO, RAISE, RAISE-SYNC, SR-TRAP, SP-ALIGN-CHECK and ALIGNED-CHECK (core/waitturn.lisp)"
    (let ((*isa-context* 'isa.a64::a64) (pkg (find-package :isa.a64)))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote) (cdr (last x))) x)
                       ((and (eq (car x) 'block) (eq (second x) 'isa.a64::a64-sem))
                        (cons 'progn (mapcar #'walk (cddr x))))
                       ((member (car x) '(let let*))
                        (list* (car x)
                               (mapcar (lambda (b) (if (consp b) (list (first b) (walk (second b))) b))
                                       (second x))
                               (mapcar #'walk (cddr x))))
                       ((or (member (car x) '(feature-case insn-pc model-value model-has ones))
                            (and (symbolp (car x)) (eq (symbol-package (car x)) pkg)
                                 (not (member (car x) '(branch-to isa.a64::raise-sync isa.a64::sr-trap
                                                        isa.a64::sp-align-check isa.a64::aligned-check)))
                                 (macro-function (car x))))
                        (walk (macroexpand-1 x)))
                       (t (mapcar #'walk x)))))
        (walk form)))))

;; Pure A57 instructions, memory loads (which check SOC-WAIT-QUIET on device accesses), counter reads
;; (SysCtr0 is constant within a microsecond), and barriers. Stores, exclusives, MSR, ERET, WFI/WFE
;; and FP/SIMD are refused automatically by DEFINE-WAIT-INSNS.
(define-wait-insns ccplex-a57-waits-p isa.a64::a64 :files (gpr nzcv tpidr tpidrro)
  :decode isa.a64::a64-decode :expand ccplex-a57-expanded
  :calls (integer-length isa.a64::a64-read-counter isa.a64::a64-counter isa.a64::a64-counter-after
          isa.a64::raise-sync isa.a64::sr-trap isa.a64::sp-align-check isa.a64::aligned-check
          isa.a64::a64-el core::order-accesses))

(defun ccplex-wait-word (cpu)
  "aligned 32-bit instruction at CPU's pc from direct RAM without side effects; #xFFFFFFFF elsewhere"
  (declare (type a64 cpu))
  (let* ((pc (a64-pc cpu))
         (fe (isa.a64::a64-fetch-pa cpu pc)))
    (declare (type u64 pc fe))
    (if (/= (logand fe isa.a64::+xl-fault+) 0)
        #xFFFFFFFF
        (let* ((pa-page (logand fe #xFFFFFFFFF000))
               (ns (bit-at fe 48))
               (pa (logior pa-page (logand pc #xFFC))))
          (declare (type u64 pa-page pa) (type (unsigned-byte 1) ns))
          (if (or (/= (bit-at fe 49) 0) (/= (soc-ram-fetch-direct-p pa-page ns) 0))
              (wmem-read 32 pa :le)
              #xFFFFFFFF)))))

(defun ccplex-wait-step (cpu)
  "one A57 step inside a wait-turn proof; breaks on any exception, wait, EL/MMU/timer/bus/watch change"
  (declare (type a64 cpu))
  (let ((el0 (a64-el cpu))
        (mgen0 (a64-mmu-gen cpu))
        (tgen0 (a64-timer-gen))
        (touch0 *soc-touch-gen*)
        (watch0 *a64-watch-n*)
        (irq0 (gic-irq-out *gic*))
        (fiq0 (gic-fiq-out *gic*)))
    (declare (type u32 el0 irq0 fiq0) (type u64 mgen0 tgen0 touch0 watch0))
    (a64-step cpu)
    (when (or (/= (a64-el cpu) el0)
              (/= (a64-mmu-gen cpu) mgen0)
              (/= (a64-timer-gen) tgen0)
              (/= *soc-touch-gen* touch0)
              (/= *a64-watch-n* watch0)
              (/= (gic-irq-out *gic*) irq0)
              (/= (gic-fiq-out *gic*) fiq0)
              (/= (a64-wait cpu) 0)
              (/= (a64-exc cpu) 0)
              (/= (a64-warm-req cpu) 0))
      (setq *wait-broken* 1)))
  nil)

(define-wait-turn ccplex-wait-turn (cpu a64) isa.a64::a64 :files (gpr nzcv tpidr tpidrro)
  :slots ((a64-npc cpu) (isa.a64::a64-pstate cpu))
  :pc (a64-pc cpu) :fetch (ccplex-wait-word cpu) :insns ccplex-a57-waits-p
  :step (ccplex-wait-step cpu) :stop (or (/= *wait-broken* 0) (/= (a64-wait cpu) 0) (/= (a64-exc cpu) 0))
  :most 64)

(declaim (type u8 *ccplex-idle-skip* *ccplex-wait-hint*)
         (type (simple-array u8 (4)) *ccplex-wait-active*)
         (type u64 *ccplex-wait-skips* *ccplex-wait-insns*))
(defparameter *ccplex-idle-skip* 1 "1: an A57 waiting loop's turns within a burst are counted at once (--no-idle-skip: 0)")
(defparameter *ccplex-wait-hint* 0 "1: CNTPCT_EL0/CNTVCT_EL0 was read outside a proof on CCPLEX")
(defparameter *ccplex-wait-active* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ccplex-wait-skips* 0 "CCPLEX bursts in which waiting turns were counted")
(defparameter *ccplex-wait-insns* 0 "CCPLEX waiting instructions counted without running")
(define-run-variables *ccplex-idle-skip* *ccplex-wait-hint* *ccplex-wait-active*
  *ccplex-wait-skips* *ccplex-wait-insns*)

(declaim (inline ccplex-wait-pc-key))
(defun ccplex-wait-pc-key (pc)
  (declare (type u64 pc))
  (wrap 32 (logxor pc (ash pc -32))))

(defun ccplex-wait-note-counter ()
  (when (= *wait-proving* 0) (setq *ccplex-wait-hint* 1))
  nil)

(defun ccplex-wait-reset ()
  (setq *ccplex-wait-hint* 0 *ccplex-wait-skips* 0 *ccplex-wait-insns* 0)
  (dotimes (i +ccplex-cores+) (setf (aref *ccplex-wait-active* i) 0))
  nil)

(defun ccplex-wait-try (n c budget)
  "if core N (C) is in a proven wait loop within BUDGET steps of the current microsecond, count remaining
   whole turns -> instructions run or counted, 0 for none"
  (declare (type u32 n budget) (type a64 c))
  (when (or (= *ccplex-idle-skip* 0) (< budget 8)
            (/= (a64-wait c) 0) (/= (a64-exc c) 0) (/= (a64-warm-req c) 0)
            (/= (a64-irq c) 0) (/= (a64-fiq c) 0) (/= (a64-serror c) 0)
            (/= (a64-virq c) 0) (/= (a64-vfiq c) 0))
    (return-from ccplex-wait-try 0))
  (let ((pck (ccplex-wait-pc-key (a64-pc c)))
        (active (aref *ccplex-wait-active* n))
        (hint *ccplex-wait-hint*))
    (declare (type u32 pck) (type u8 active hint))
    (when (= hint 1) (setq *ccplex-wait-hint* 0))
    (unless (or (= active 1)
                (and (= hint 1) (wait-worth-p))
                (wait-place-worth-p pck))
      (return-from ccplex-wait-try 0))
    (let ((ran (ccplex-wait-turn c budget)))
      (declare (type u32 ran))
      (wait-place-ended pck)
      (if (> *wait-counted* 0)
          (progn
            (setf (aref *ccplex-wait-active* n) 1)
            (setq *ccplex-count-look* 0)
            (setq *ccplex-wait-skips* (wrap 64 (+ *ccplex-wait-skips* 1))
                  *ccplex-wait-insns* (wrap 64 (+ *ccplex-wait-insns* *wait-counted*))))
          (setf (aref *ccplex-wait-active* n) 0))
      ran)))
