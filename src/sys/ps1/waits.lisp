;;;; waits.lisp - an R3000A loop that only waits: one turn run and proved, the others up to the next event counted.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A PS1 program often waits by polling I_STAT, GPUSTAT, DMA status or a RAM word until an interrupt or
;;;; hardware event arrives. One turn of the loop is run and proved to change nothing (core/waitturn.lisp),
;;;; measuring its exact instruction count and cycle cost (from PS1-CPU-CHARGE, warm icache or uncached KSEG1),
;;;; and the remaining whole turns up to the earliest event or register change are counted at once.

(in-package :sys.ps1)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun r3000a-expanded (body) (isa.mips::mips-expand-own body 'isa.mips::r3000a)))

(define-wait-insns r3000a-waits-p isa.mips::r3000a :files (gpr hi lo) :decode isa.mips::r3000a-decode
  :expand r3000a-expanded)

(declaim (type u8 *idle-skip* *ps1-wait-hint*)
         (type u32 *ps1-wait-pc0* *ps1-wait-snap-n* *ps1-wait-vtimes* *ps1-wait-vkeep*)
         (type u64 *idle-skips* *idle-insns* *ps1-wait-insns0* *ps1-wait-snap-now*))
(defparameter *idle-skip* 1 "1: a waiting loop's turns up to the next event are counted at once (--no-idle-skip: 0)")
(defparameter *idle-skips* 0 "wait proofs that counted remaining turns")
(defparameter *idle-insns* 0 "the instructions counted without running")
(defparameter *ps1-wait-hint* 0 "1: a quiet poll status register was read outside a proof")
(defparameter *ps1-wait-pc0* 0)
(defparameter *ps1-wait-insns0* 0)
(defparameter *ps1-wait-snap-n* 0)
(defparameter *ps1-wait-snap-now* 0)
(defparameter *ps1-wait-vtimes* 0)
(defparameter *ps1-wait-vkeep* 1)
;; how a loop is run, not what the machine is: in no save state
(define-run-variables *idle-skip* *idle-skips* *idle-insns* *ps1-wait-hint*
  *ps1-wait-pc0* *ps1-wait-insns0* *ps1-wait-snap-n* *ps1-wait-snap-now* *ps1-wait-vtimes* *ps1-wait-vkeep*)

(defun ps1-gpustat-quiet-until ()
  "earliest CPU cycle at which GPUSTAT can change (GPU busy clear, video beam transition, or *NEXT-EVENT*)"
  (video-sync)
  (let* ((u *next-event*)
         (busy (if (= *gpu-sh-dirty* 1) *gpu-sh-busy-until* *gpu-busy-until*))
         (beam (gclk-cycle *video-gclk*)))
    (declare (type u64 u busy beam))
    (when (and (> busy *now*) (< busy u)) (setq u busy))
    (cond ((<= beam *now*) 0)
          ((< beam u) beam)
          (t u))))

;; Register-level quiescence for PS1 I/O reads during wait-turn proofs (core/waitturn.lisp):
;;   - SIO0 STAT (1F801044h): changes only on SIO event or CPU write.
;;   - I_STAT (1F801070h): changes only on an event or write; while an enabled IRQ rise is still pending
;;     (*IRQ-DUE* > *NOW*), reading I_STAT brings it forward so :until 0 breaks the proof.
;;   - I_MASK (1F801074h): changes only on CPU write.
;;   - DMA regs (1F801080h..1F8010FFh): change only on DMA event or CPU write.
;;   - CDROM status (1F801800h, 1 byte only; 1F801801h..1F801803h pop FIFOs): changes only on CDROM event or write.
;;   - GPUSTAT (1F801814h): changes at *GPU-BUSY-UNTIL*, video beam transitions, or *NEXT-EVENT*.
;;   - SPU STAT (1F801DAEh): its capture-half bit (bit 11) flips only at 256-sample boundaries;
;;     SPU-SCHEDULE (spu.lisp, SPU-SCHED-BATCHES = 8 * 32 = 256 samples) places an SPU event on
;;     every 256-sample boundary, so SPU STAT changes only on an SPU event or CPU write.
;;     (If SPU-SCHED-BATCHES ever exceeds 8, SPU STAT must compute its next 256-sample flip instead.)
;; Timers (1F801100h..1F80112Fh), GPUREAD, CDROM FIFOs, SIO0 data and MDEC stay unlisted and break any proof.
(define-wait-quiet ps1-io-wait-quiet (a)
  (#x1F801044 4 :until *next-event*)
  (#x1F801070 4 :until (if (and (/= (logand *i-stat* *i-mask*) 0) (> *irq-due* *now*)) 0 *next-event*))
  (#x1F801074 4 :until *next-event*)
  (#x1F801080 #x80 :until *next-event*)
  (#x1F801800 1 :until *next-event*)
  (#x1F801814 4 :until (ps1-gpustat-quiet-until))
  (#x1F801DAE 2 :until *next-event*))

(defun ps1-io-wait-read (a)
  "called from PORT-READ with physical I/O address A: check quiescence during a proof, else hint poll registers"
  (declare (type u32 a))
  (if (= *wait-proving* 1)
      (ps1-io-wait-quiet a)
      (when (or (= a #x1F801070) (= a #x1F801814) (and (>= a #x1F801080) (< a #x1F801100)))
        (setq *ps1-wait-hint* 1)))
  nil)

(defun ps1-wait-word (cpu)
  "the word at the pc when it is aligned in RAM (KUSEG/KSEG0/KSEG1); FFFFFFFFh for any other address"
  (declare (type mips cpu))
  (let ((pc (mips-pc cpu)))
    (declare (type u32 pc))
    (if (and (< pc #xC0000000) (= (logand pc 3) 0) (< (logand pc #x1FFFFFFF) #x800000))
        (ram-read32 (logand pc #x1FFFFF))
        #xFFFFFFFF)))

(defun ps1-wait-step (cpu)
  "one R3000A step inside a wait-turn proof, tracking Brent snapshot cycles and breaking on exceptions or icache fills"
  (declare (type mips cpu))
  (let ((pc-before (mips-pc cpu))
        (n (wrap 32 (- *insns* *ps1-wait-insns0*))))
    (declare (type u32 pc-before n))
    (when (and (> n 0) (= pc-before *ps1-wait-pc0*))
      (setq *ps1-wait-vtimes* (+ *ps1-wait-vtimes* 1))
      (when (= *ps1-wait-vtimes* *ps1-wait-vkeep*)
        (setq *ps1-wait-snap-n* n
              *ps1-wait-snap-now* *now*
              *ps1-wait-vtimes* 0
              *ps1-wait-vkeep* (* 2 *ps1-wait-vkeep*))))
    (setq *fetch-cycles* 1 *data-cycles* 0 *fetch-word* 0)
    (keeping-load-old (cpu)
      (if (= (r3000a-interrupt cpu) 0)
          (progn
            (isa.mips::r3000a-step cpu)
            (unless (= (mips-exc cpu) 0)
              (setq *wait-broken* 1)
              (r3000a-take-exception cpu)))
          (setq *wait-broken* 1))
      (ps1-cpu-charge cpu))
    (setq *insns* (+ *insns* 1))
    ;; A cached fetch that missed filled an icache line, so the next turn would take fewer cycles:
    ;; break this cold turn so only steady-state (all hits, or uncached fetches) loops are counted.
    (when (or (and (= *cpi* 0) (> *fetch-cycles* 1) (< pc-before #xA0000000) (logbitp 11 *cache-ctl*))
              (> *muldiv-free* *now*) (> *gte-free* *now*)
              (> *dma-busy-until* *now*))
      (setq *wait-broken* 1)))
  nil)

(define-wait-turn r3000a-wait-turn (cpu mips) isa.mips::r3000a :files (gpr hi lo)
  :slots ((mips-npc cpu) (mips-bd cpu) (mips-jmp cpu)
          (if (= (logior (mips-bd cpu) (mips-jmp cpu)) 0) 0 (mips-nnpc cpu))
          (mips-ldr cpu) (if (= (mips-ldr cpu) 0) 0 (mips-ldv cpu)))
  :pc (mips-pc cpu) :fetch (ps1-wait-word cpu) :insns r3000a-waits-p
  :step (ps1-wait-step cpu) :stop (or (>= *now* *next-event*) (/= *wait-broken* 0))
  :clock *now* :cpi 1)

(defun ps1-wait-try (cpu)
  "if CPU is in a proven wait loop, count whole turns up to the next event -> 1 when steps ran or were counted, 0 else"
  (declare (type mips cpu))
  (when (or (= *idle-skip* 0)
            (/= (mips-bd cpu) 0) (/= (mips-jmp cpu) 0) (/= (mips-exc cpu) 0) (/= (mips-ldr cpu) 0)
            (logbitp 16 (aref (mips-cop0 cpu) 12))
            (> *dma-busy-until* *now*)
            (r3000a-interrupt-pending-p cpu)
            (> *muldiv-free* *now*) (> *gte-free* *now*)
            (<= *next-event* (+ *now* 8))
            (and (/= *insn-limit* 0) (<= *insn-limit* (+ *insns* 2))))
    (return-from ps1-wait-try 0))
  (let ((pc (mips-pc cpu))
        (hint *ps1-wait-hint*))
    (declare (type u32 pc) (type u8 hint))
    (when (= hint 1) (setq *ps1-wait-hint* 0))
    (unless (or (and (= hint 1) (wait-worth-p)) (wait-place-worth-p pc))
      (return-from ps1-wait-try 0))
    (let ((probe 256))
      (declare (type u32 probe))
      (when (/= *insn-limit* 0)
        (let ((left (- *insn-limit* *insns*)))
          (declare (type u64 left))
          (when (< left probe) (setq probe (wrap 32 left)))))
      (setq *ps1-wait-pc0* pc
            *ps1-wait-insns0* *insns*
            *ps1-wait-snap-n* 0
            *ps1-wait-snap-now* *now*
            *ps1-wait-vtimes* 0
            *ps1-wait-vkeep* 1)
      (r3000a-wait-turn cpu probe)
      (wait-place-ended pc)
      (let ((ran-real (wrap 32 (- *insns* *ps1-wait-insns0*))))
        (declare (type u32 ran-real))
        (when (and (> *wait-counted* 0) (> ran-real *ps1-wait-snap-n*))
          (let* ((turn (- ran-real *ps1-wait-snap-n*))
                 (turn-cycles (- *now* *ps1-wait-snap-now*))
                 (until (if (< *wait-quiet-until* *next-event*) *wait-quiet-until* *next-event*))
                 (rem-cycles (if (> until *now*) (- until *now*) 0))
                 (reps (if (> turn-cycles 0) (floor rem-cycles turn-cycles) 0)))
            (declare (type u32 turn) (type u64 turn-cycles until rem-cycles reps))
            (when (/= *insn-limit* 0)
              (let ((rem-insns (if (> *insn-limit* *insns*) (- *insn-limit* *insns*) 0)))
                (declare (type u64 rem-insns))
                (setq reps (min reps (floor rem-insns turn)))))
            (when (> reps 0)
              (let ((skip-insns (* reps turn))
                    (skip-cycles (* reps turn-cycles)))
                (declare (type u64 skip-insns skip-cycles))
                (setq *now* (+ *now* skip-cycles)
                      *insns* (+ *insns* skip-insns)
                      *idle-skips* (+ *idle-skips* 1)
                      *idle-insns* (+ *idle-insns* skip-insns))))))
        (if (> ran-real 0) 1 0)))))
