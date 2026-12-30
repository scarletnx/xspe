;;;; z80.lisp - shared Z80 recompiler glue: 1-3 byte native blocks, per-slot T-state/R accounting, run entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared by every machine whose machine.cmake sets XSPE_MACHINE_REC z80 (or
;;;; XSPE_MACHINE_REC_SECOND z80). Uses the zero-file automatic pair
;;;; (XSPE_AUTO_PAIR_z80x86 / z80a64 in cmake/pairplans.cmake) and
;;;; DEFINE-REC-EMITTERS (src/rec/guest.lisp) without redefining shared emit.lisp
;;;; offsets (#2987).
;;;;
;;;;  - Code. Eligibility comes from the machine's Z80-REC-CODE-P and reads
;;;;    come from its side-effect-free Z80-REC-PEEK8 (src/isa/z80/bus.lisp).
;;;;    REC-FETCH packs up to 4 little-endian bytes so 1- to 3-byte unprefixed
;;;;    instructions decode natively, while REC-OUTSIDE-P stops a block before
;;;;    any multi-byte instruction straddling outside eligible code. Any bank
;;;;    switch or tracked RAM write calls Z80-REC-INVALIDATE.
;;;;  - Time & R. Each native instruction in a block is a fixed-cycle,
;;;;    non-memory register/immediate/control-flow instruction (1-3 bytes,
;;;;    4/6/7/10/11/12 T-states). Pass 2 records cumulative T-states and 7-bit R
;;;;    increments per instruction index, saved per block slot in REC-SLOT-FILLED.
;;;;    Prefix exits cut blocks strictly before BUDGET T-states pass, and
;;;;    REC-ACCOUNT charges the exact cumulative cycles and R for ran native ops.
;;;;  - Interrupts & HALT. A block runs only when no NMI edge, maskable IRQ,
;;;;    EI delay, HALT, or exception is pending. Fallback-only or out-of-code
;;;;    addresses step directly through Z80-STEP-DT without entering the table.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-z80-variant-p (variant)
    "true when VARIANT touches only registers, state slots, flags, or npc with no memory reads"
    (every (lambda (w)
             (and (member (caar w) '(:gpr :gpr-then :rf :slot :field :npc))
                  (not (rec-plan-reads-memory-p (cdr w)))))
           (third variant)))

  (defun rec-z80-plans ()
    "keep fixed-cycle non-memory Z80 variants (1-3 bytes) for native block emission"
    (loop for (name . variants) in (rec-host-tilings 'isa.z80::z80 'isa.z80::z80)
          for insn = (find-insn 'isa.z80::z80 name)
          for cyc = (and insn (getf (insn-props insn) :cycles))
          for kept = (and insn (integerp cyc) (> cyc 0)
                          (remove-if-not #'rec-z80-variant-p variants))
          when kept collect (cons name kept))))

(define-rec-emitters :z80 :isa isa.z80::z80 :prefix rec :decode isa.z80::z80-decode
  :plans (rec-z80-plans) :step (rec-step-address (wrap 32 insn)) :native-p t)

;;; ---- 32-bit fetch window, code bounds, and per-slot T-state/R tables -------------------------------

(defconstant +rec-z80-stride+ #.(+ +rec-max-insns+ 1))

(declaim (type u8 *rec-z80-fetch-ok*)
         (type u32 *rec-z80-cur-n* *rec-z80-active-slot*)
         (type (simple-array u16 (#.+rec-z80-stride+)) *rec-z80-cur-cyc*)
         (type (simple-array u8 (#.+rec-z80-stride+)) *rec-z80-cur-r*)
         (type (simple-array u16 (#.(* +rec-slots+ +rec-z80-stride+))) *rec-z80-slot-cyc*)
         (type (simple-array u8 (#.(* +rec-slots+ +rec-z80-stride+))) *rec-z80-slot-r*))
(define-tls *rec-z80-fetch-ok* *rec-z80-cur-n* *rec-z80-active-slot* *rec-z80-cur-cyc* *rec-z80-cur-r*)
(defparameter *rec-z80-fetch-ok* 0 "4-bit mask of bytes at last REC-FETCH address satisfying Z80-REC-CODE-P")
(defparameter *rec-z80-cur-n* 0 "number of leading native instructions emitted in current pass-2 block")
(defparameter *rec-z80-active-slot* 0 "slot of the currently executing Z80 block")
(defparameter *rec-z80-cur-cyc* (make-array +rec-z80-stride+ :element-type 'u16 :initial-element 0))
(defparameter *rec-z80-cur-r* (make-array +rec-z80-stride+ :element-type 'u8 :initial-element 0))
(defparameter *rec-z80-slot-cyc*
  (make-array (* +rec-slots+ +rec-z80-stride+) :element-type 'u16 :initial-element 0))
(defparameter *rec-z80-slot-r*
  (make-array (* +rec-slots+ +rec-z80-stride+) :element-type 'u8 :initial-element 0))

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

(defmacro define-rec-z80-ends ()
  (let ((ends-cases (rec-auto-ends-cases 'isa.z80::z80 'isa.z80::z80)))
    `(defun rec-ends-block-p (insn)
       (declare (type u32 insn))
       (or ,@(when ends-cases `((case (isa.z80::z80-decode insn) ,@ends-cases)))
           (not (rec-native-p insn))))))

(define-rec-z80-ends)

(defun rec-insn-bytes (insn)
  (declare (type u32 insn))
  (isa.z80::z80-insn-bytes insn))

(defun rec-block-begin (key)
  (declare (type u64 key) (ignore key))
  (rec-begin)
  (setq *rec-z80-cur-n* 0)
  (setf (aref *rec-z80-cur-cyc* 0) 0
        (aref *rec-z80-cur-r* 0) 0)
  nil)

(defun rec-delay-branch-p (at insn)
  (declare (type u64 at) (type u32 insn) (ignore at insn))
  nil)

(defun rec-hook-p (insn)
  (declare (type u32 insn) (ignore insn))
  nil)

(defun rec-outside-p (insn)
  (declare (type u32 insn))
  (not (rec-z80-bytes-in-code-p insn)))

(defun rec-count-one (insn)
  (declare (type u32 insn))
  (unless (rec-native insn nil)
    (rec-note-feat +rec-feat-fallback+))
  nil)

(defun rec-emit-one (at i insn)
  (declare (type u64 at) (type u32 i insn))
  (if (rec-native insn t)
      (let ((k *rec-z80-cur-n*))
        (declare (type u32 k))
        (when (< k +rec-max-insns+)
          (setf (aref *rec-z80-cur-cyc* (+ k 1))
                (+ (aref *rec-z80-cur-cyc* k) (isa.z80::z80-insn-cycles insn))
                (aref *rec-z80-cur-r* (+ k 1))
                (+ (aref *rec-z80-cur-r* k) (isa.z80::z80-insn-r insn))
                *rec-z80-cur-n* (+ k 1)))
        t)
      (progn
        (rec-emit-fallback at i insn (rec-step-address (wrap 32 insn)))
        nil)))

(defun rec-insn-done (insn fallback)
  (declare (type u32 insn fallback) (ignore insn fallback))
  nil)

(defun rec-block-end-sync (at)
  (declare (type u64 at) (ignore at))
  nil)

(defun rec-block-counted (n)
  (declare (type u32 n))
  n)

(defun rec-block-end-pc (at)
  (declare (type u64 at) (ignore at))
  nil)

(defun rec-slot-filled (slot)
  "save cumulative T-state and R increments for the block committed into SLOT"
  (declare (type u32 slot))
  (let ((base (* slot +rec-z80-stride+))
        (k *rec-z80-cur-n*))
    (declare (type u32 base k))
    (dotimes (i (+ k 1))
      (setf (aref *rec-z80-slot-cyc* (+ base i)) (aref *rec-z80-cur-cyc* i)
            (aref *rec-z80-slot-r* (+ base i)) (aref *rec-z80-cur-r* i))))
  nil)

;;; ---- R / T-state accounting, invalidation, and interpreter entry -----------------------------------

(declaim (type u8 *rec-z80-dirty*) (type u64 *rec-z80-resets*))
(defparameter *rec-z80-dirty* 0 "1: drop the block cache before the next lookup")
(defparameter *rec-z80-resets* 0 "block cache drops requested by Z80-REC-INVALIDATE")

;; baseline cost model for DEFINE-REC-PREFIX-RUN (4 T-states minimum per step);
;; exact variable T-states and R increments are charged via REC-Z80-CHARGE from *REC-Z80-SLOT-CYC*/*REC-Z80-SLOT-R*
(defun rec-z80-charge (cpu n)
  "charge cumulative T-states and 7-bit R increments for N newly completed native instructions"
  (declare (type isa.z80::z80 cpu) (type u32 n))
  (let* ((upto *rec-charged*)
         (prev (- upto n))
         (base (* *rec-z80-active-slot* +rec-z80-stride+))
         (c0 (aref *rec-z80-slot-cyc* (+ base prev)))
         (c1 (aref *rec-z80-slot-cyc* (+ base upto)))
         (r0 (aref *rec-z80-slot-r* (+ base prev)))
         (r1 (aref *rec-z80-slot-r* (+ base upto)))
         (dt (- c1 c0))
         (dr (- r1 r0))
         (r (isa.z80::z80-r cpu)))
    (declare (type u32 upto prev base c0 c1 r0 r1 dt dr) (type u8 r))
    (setf (isa.z80::z80-cycles cpu) (wrap 64 (+ (isa.z80::z80-cycles cpu) dt)))
    (setf (isa.z80::z80-r cpu) (logior (logand r #x80) (logand (+ r dr) #x7F))))
  nil)

(define-access-costs :fixed :key :z80
  :cycles 4
  :clock (isa.z80::z80-cycles cpu)
  :after (let ((r (isa.z80::z80-r cpu)))
           (declare (type u8 r))
           (setf (isa.z80::z80-r cpu) (logior (logand r #x80) (logand (+ r n) #x7F)))))

(define-rec-prefix-run isa.z80::z80 :step isa.z80::z80-step
  :cost (access-cost-step :z80)
  :stops ((isa.z80::z80-halt cpu))
  :charge (rec-z80-charge cpu n))

(defun rec-z80-fit (slot k budget)
  "how many of the K leading native instructions in SLOT finish strictly before BUDGET T-states"
  (declare (type u32 slot k) (type u64 budget))
  (if (= budget 0)
      0
      (let ((base (* slot +rec-z80-stride+))
            (m 0))
        (declare (type u32 base m))
        (loop while (and (< m k)
                         (< (aref *rec-z80-slot-cyc* (+ base m 1)) budget))
              do (setq m (+ m 1)))
        m)))

(defun rec-run-prefix (cpu slot budget room)
  "run block in SLOT within BUDGET T-states and ROOM instructions -> instructions run"
  (declare (type isa.z80::z80 cpu) (type u32 slot) (type u64 budget room))
  (let* ((len (aref *rec-len* slot))
         (k (logcount (aref *rec-mask* slot)))
         (natives (rec-z80-fit slot k budget))
         (fit (min (if (= room 0) len (min len room))
                   (if (>= natives k) len natives))))
    (declare (type u32 len k natives fit))
    (if (or (= k 0) (= fit 0))
        0
        (progn
          (setq *rec-z80-active-slot* slot
                *rec-blk-native* k
                *rec-charged* 0
                *rec-entered* (+ *rec-entered* 1))
          (let ((ran (host-code-run-upto (aref *rec-entry* slot) cpu fit)))
            (declare (type u32 ran))
            (rec-account cpu (min ran k))
            (rec-count-run slot ran))))))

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
