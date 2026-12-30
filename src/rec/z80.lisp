;;;; z80.lisp - shared Z80 recompiler glue: 1-3 byte native blocks, per-insn T-state/R accounting, run entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared by every machine whose machine.cmake sets XSPE_MACHINE_REC z80 (or
;;;; XSPE_MACHINE_REC_SECOND z80). Uses the zero-file automatic pair
;;;; (XSPE_AUTO_PAIR_z80x86 / z80a64 in cmake/pairplans.cmake),
;;;; DEFINE-REC-BLOCK-GUEST, and DEFINE-REC-PREFIX-RUN (src/rec/guest.lisp)
;;;; without redefining any shared offset function of emit.lisp (#2987).
;;;;
;;;;  - Code. Eligibility comes from the machine's Z80-REC-CODE-P and reads
;;;;    come from its side-effect-free Z80-REC-PEEK8 (src/isa/z80/bus.lisp).
;;;;    REC-FETCH packs up to 4 little-endian bytes so 1- to 3-byte unprefixed
;;;;    instructions decode natively, while REC-Z80-OUTSIDE-P stops a block
;;;;    before any multi-byte instruction straddling outside eligible code. Any
;;;;    bank switch or tracked RAM write calls Z80-REC-INVALIDATE.
;;;;  - Time & R. Native instructions are fixed-cycle non-memory register,
;;;;    immediate, and control-flow ops (1-3 bytes, 4/6/7/10/11/12 T-states).
;;;;    DEFINE-REC-BLOCK-GUEST packs per-block T-state and 7-bit R totals into
;;;;    a single u32 per slot, and DEFINE-REC-PREFIX-RUN (:cost :per-insn) cuts
;;;;    blocks strictly before BUDGET T-states pass and charges exact cycles/R.
;;;;  - Interrupts & HALT. A block runs only when no NMI edge, maskable IRQ,
;;;;    EI delay, HALT, or exception is pending. Fallback-only or out-of-code
;;;;    addresses step directly through Z80-STEP-DT without entering the table.

(in-package :rec)

(declaim (type u8 *rec-z80-fetch-ok*))
(define-tls *rec-z80-fetch-ok*)
(defparameter *rec-z80-fetch-ok* 0 "4-bit mask of bytes at last REC-FETCH address satisfying Z80-REC-CODE-P")

(defun rec-fetch (addr)
  "side-effect-free 32-bit little-endian window at 16-bit Z80 address ADDR;
   records byte eligibility in *REC-Z80-FETCH-OK* and returns RST 38h when byte 0 is outside code"
  (declare (type u64 addr))
  (let ((a (logand addr #xFFFF)))
    (declare (type u32 a))
    (if (not (isa.z80::z80-rec-code-p a))
        (progn (setq *rec-z80-fetch-ok* 0) #xFF)
        (let* ((a1 (logand (+ a 1) #xFFFF))
               (a2 (logand (+ a 2) #xFFFF))
               (a3 (logand (+ a 3) #xFFFF))
               (ok1 (isa.z80::z80-rec-code-p a1))
               (ok2 (isa.z80::z80-rec-code-p a2))
               (ok3 (isa.z80::z80-rec-code-p a3))
               (b0 (isa.z80::z80-rec-peek8 a))
               (b1 (if ok1 (isa.z80::z80-rec-peek8 a1) 0))
               (b2 (if ok2 (isa.z80::z80-rec-peek8 a2) 0))
               (b3 (if ok3 (isa.z80::z80-rec-peek8 a3) 0)))
          (declare (type u32 a1 a2 a3 b0 b1 b2 b3))
          (setq *rec-z80-fetch-ok*
                (logior 1 (if ok1 2 0) (if ok2 4 0) (if ok3 8 0)))
          (logior b0 (ash b1 8) (ash b2 16) (ash b3 24))))))

(defun rec-z80-bytes-in-code-p (insn)
  "true when every encoded byte of INSN at the last REC-FETCH address lies in eligible code"
  (declare (type u32 insn))
  (let* ((nb (isa.z80::z80-insn-bytes insn))
         (need (- (ash 1 nb) 1)))
    (declare (type u32 nb need))
    (= (logand *rec-z80-fetch-ok* need) need)))

(defun rec-z80-outside-p (insn)
  (declare (type u32 insn))
  (not (rec-z80-bytes-in-code-p insn)))

(define-rec-block-guest :z80
  :insn-bytes isa.z80::z80-insn-bytes
  :cycles isa.z80::z80-insn-cycles
  :extra isa.z80::z80-insn-r
  :outside-p rec-z80-outside-p)

;;; ---- R / T-state accounting, invalidation, and interpreter entry -----------------------------------

(declaim (type u8 *rec-z80-dirty*) (type u64 *rec-z80-resets*))
(defparameter *rec-z80-dirty* 0 "1: drop the block cache before the next lookup")
(defparameter *rec-z80-resets* 0 "block cache drops requested by Z80-REC-INVALIDATE")

(define-rec-prefix-run isa.z80::z80 :step isa.z80::z80-step
  :cost :per-insn
  :stops ((isa.z80::z80-halt cpu))
  :charge (let ((r (isa.z80::z80-r cpu)))
            (declare (type u8 r))
            (setf (isa.z80::z80-cycles cpu) (wrap 64 (+ (isa.z80::z80-cycles cpu) cycles))
                  (isa.z80::z80-r cpu) (logior (logand r #x80) (logand (+ r extra) #x7F)))))

(defun isa.z80::z80-rec-invalidate ()
  "mark the Z80 block cache dirty (dropped safely before the next lookup)"
  (setq *rec-z80-dirty* 1)
  nil)

(defun rec-z80-check-dirty ()
  (when (/= *rec-z80-dirty* 0)
    (rec-reset)
    (setq *rec-z80-dirty* 0
          *rec-z80-resets* (+ *rec-z80-resets* 1)))
  nil)

(defun rec-z80-pending-event-p (cpu)
  "true when an interrupt, EI delay, HALT, or exception prevents entering a block"
  (declare (type isa.z80::z80 cpu))
  (or (/= (isa.z80::z80-halt cpu) 0)
      (/= (isa.z80::z80-eidelay cpu) 0)
      (/= (isa.z80::z80-exc cpu) 0)
      (with-isa (isa.z80::z80) (interrupt-p))))

(defun rec-z80-eligible-at-p (addr)
  "true when the instruction at 16-bit ADDR is native and every byte lies in eligible code"
  (declare (type u32 addr))
  (let ((w (rec-fetch addr)))
    (declare (type u32 w))
    (and (rec-native-p w)
         (rec-z80-bytes-in-code-p w))))

(defun isa.z80::z80-step-block-dt (cpu budget room &optional (min-cycles 0))
  "run a recompiled Z80 block at CPU's PC when eligible, else one interpreted step;
   sets ISA.Z80:*Z80-LAST-RAN* and returns elapsed T-states (clamped below at MIN-CYCLES)"
  (declare (type isa.z80::z80 cpu) (type u32 budget room min-cycles))
  (let* ((pc (isa.z80::z80-pc cpu))
         (a (logand pc #xFFFF)))
    (declare (type u32 pc a))
    (if (or (= *rec-enabled* 0)
            (rec-z80-pending-event-p cpu)
            (not (rec-z80-eligible-at-p a)))
        (progn
          (setq isa.z80::*z80-last-ran* 1)
          (isa.z80::z80-step-dt cpu min-cycles))
        (progn
          (rec-z80-check-dirty)
          (let* ((before (isa.z80::z80-cycles cpu)) (ran (rec-run-prefix cpu (rec-lookup pc) budget room)))
            (declare (type u64 before) (type u32 ran))
            (setq isa.z80::*z80-last-ran* (max ran 1))
            (if (= ran 0)
                (isa.z80::z80-step-dt cpu min-cycles)
                (max min-cycles (wrap 32 (- (isa.z80::z80-cycles cpu) before)))))))))

(defun rec-summary ()
  "print the Z80 recompiler's block and native-instruction counts"
  (rec-say-blocks)
  (host-write-string " (invalidations ") (host-write-udec *rec-z80-resets*) (host-write-string ")")
  (rec-say-runs))
