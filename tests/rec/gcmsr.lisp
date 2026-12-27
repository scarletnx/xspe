;;;; gcmsr.lisp - regression test for native OEA-32 mfmsr/mtmsr in the GameCube Gekko -> x86-64 recompiler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies exact interpreter parity and native in-block execution for:
;;;;   1. OSDisableInterrupts / OSRestoreInterrupts (EE 1->0->1, no pending IRQ): 100% native, zero fallbacks.
;;;;   2. mtmsr enabling EE with a pending PI interrupt: exits block cleanly and delivers #x500 before next insn.
;;;;   3. mtmsr enabling EE with a pending DEC interrupt: exits block cleanly and delivers #x900 before next insn.
;;;;   4. mfmsr and mtmsr in user mode (MSR[PR]=1): traps cleanly to Program exception #x700 (SRR1 privileged bit).
;;;;   5. mtmsr changing a mode bit outside EE/RI (MSR[FP]): exits block cleanly and matches interpreter state.

(in-package :rec)

(defconstant +msr-code+ #x10000)

(defmacro msr-word (name &rest given)
  "encode PPC32 instruction NAME with GIVEN keyword fields (all others 0) at compile time"
  (let* ((sym (if (and (consp name) (eq (car name) 'quote)) (second name) name))
         (insn (or (find-insn 'isa.ppc::ppu (intern (symbol-name sym) :isa.ppc))
                   (error "gcmsr: no instruction ~A" sym))))
    (apply #'isa-encode 'isa.ppc::ppu (insn-name insn)
           (loop for (f nil nil) in (insn-fields insn)
                 for k = (intern (symbol-name f) :keyword)
                 for v = (cond ((and (eq k :spr) (getf given k))
                                (logior (ash (logand (getf given k) 31) 5) (ash (getf given k) -5)))
                               ((getf given k))
                               (t 0))
                 append (list k v)))))

(defmacro put-insns (pa &rest forms)
  `(progn
     ,@(loop for f in forms for off from 0 by 4
             collect `(sys.gc::gc-write32 (+ ,pa ,off) ,f))))

(defun setup-base (msr pc)
  (declare (type u32 msr pc))
  (sys.gc::gc-reset)
  (rec-reset)
  (rec-link-forget)
  (let ((cpu sys.gc::*cpu*))
    ;; Map all 24 MiB of MEM1 via IBAT0/DBAT0 (32 MiB cached, Vs=1, Vp=1) and IBAT1/DBAT1 (uncached)
    (setf (aref (isa.ppc::ppu-spr cpu) 528) #x800003FF
          (aref (isa.ppc::ppu-spr cpu) 529) 2
          (aref (isa.ppc::ppu-spr cpu) 530) #xC0001FFF
          (aref (isa.ppc::ppu-spr cpu) 531) #x2A
          (aref (isa.ppc::ppu-spr cpu) 536) #x800003FF
          (aref (isa.ppc::ppu-spr cpu) 537) 2
          (aref (isa.ppc::ppu-spr cpu) 538) #xC0001FFF
          (aref (isa.ppc::ppu-spr cpu) 539) #x2A
          (ppu-msr cpu) msr
          (ppu-pc cpu) pc
          (ppu-npc cpu) pc)
    ;; External interrupt (#x500, runs in real mode DR=0): r6 += 1, mask PI INTMR (#x0C003004) = 0, rfi
    (put-insns #x500
      (msr-word 'addi :rt 6 :ra 6 :si 1)
      (msr-word 'addis :rt 7 :ra 0 :si #x0C00)
      (msr-word 'ori :rs 7 :ra 7 :ui #x3004)
      (msr-word 'addi :rt 8 :ra 0 :si 0)
      (msr-word 'stw :rs 8 :ra 7 :d 0)
      (msr-word 'rfi))
    ;; Program exception (#x700): r6 += 3, r7 = SRR1, halt self-loop
    (put-insns #x700
      (msr-word 'addi :rt 6 :ra 6 :si 3)
      (msr-word 'mfspr :rt 7 :spr 27)
      (msr-word 'b :li 0 :aa 0 :lk 0))
    ;; Decrementer (#x900): r6 += 2, rfi
    (put-insns #x900
      (msr-word 'addi :rt 6 :ra 6 :si 2)
      (msr-word 'rfi))
    ;; Keep VI events far away so only our explicit IRQs fire
    (setq sys.gc::*next-event* #x100000000
          sys.gc::*cpi* 1
          sys.gc::*frame-limit* 0))
  nil)

(declaim (type u32 *fails*))
(defparameter *fails* 0)

(defun check-eq (label name a b)
  (declare (type string label name) (type u64 a b))
  (when (/= a b)
    (host-write-string "FAIL ") (host-write-string label) (host-write-string " ")
    (host-write-string name) (host-write-string ": got ") (host-write-hex a 8)
    (host-write-string " want ") (host-write-hex b 8) (host-newline)
    (setq *fails* (+ *fails* 1)))
  nil)

(defun run-case (case-id mode)
  (declare (type u32 case-id) (type u8 mode))
  (let ((pc (+ #x80000000 +msr-code+))
        (cpu sys.gc::*cpu*))
    (declare (type u32 pc))
    (case case-id
      (0 ; OSDisableInterrupts / OSRestoreInterrupts loop, 50 iterations, no pending IRQ
       (setup-base #xB032 pc)
       (setf (ppu-ctr cpu) 50)
       (put-insns +msr-code+
         (msr-word 'mfmsr :rt 4)
         (msr-word 'rlwinm :rs 4 :ra 5 :sh 0 :mb 17 :me 15) ; clear EE (bit 15 LSB-0 = bit 16 MSB-0)
         (msr-word 'mtmsr :rs 5)
         (msr-word 'addi :rt 3 :ra 3 :si 1)
         (msr-word 'mtmsr :rs 4)
         (msr-word 'bc :bo 16 :bi 0 :bd #x3FFB :aa 0 :lk 0) ; bdnz -20
         (msr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 301))
      (1 ; mtmsr EE 0->1 with pending PI IRQ
       (setup-base #x3032 pc)
       (sys.gc::pi-set sys.gc::+int-vi+ 1)
       (sys.gc::pi-write32 #x04 sys.gc::+int-vi+)
       (put-insns +msr-code+
         (msr-word 'mfmsr :rt 4)
         (msr-word 'ori :rs 4 :ra 5 :ui #x8000)
         (msr-word 'mtmsr :rs 5)
         (msr-word 'addi :rt 3 :ra 3 :si 99)
         (msr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 20))
      (2 ; mtmsr EE 0->1 with pending DEC IRQ
       (setup-base #x3032 pc)
       (sys.gc::dec-event)
       (put-insns +msr-code+
         (msr-word 'mfmsr :rt 4)
         (msr-word 'ori :rs 4 :ra 5 :ui #x8000)
         (msr-word 'mtmsr :rs 5)
         (msr-word 'addi :rt 3 :ra 3 :si 77)
         (msr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 20))
      (3 ; user mode PR=1 mfmsr trap
       (setup-base #x7032 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 4) #x12345678)
       (put-insns +msr-code+
         (msr-word 'mfmsr :rt 4)
         (msr-word 'addi :rt 3 :ra 3 :si 1)
         (msr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 10))
      (4 ; user mode PR=1 mtmsr trap
       (setup-base #x7032 pc)
       (setf (aref (isa.ppc::ppu-gpr cpu) 5) #xB032)
       (put-insns +msr-code+
         (msr-word 'mtmsr :rs 5)
         (msr-word 'addi :rt 3 :ra 3 :si 1)
         (msr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 10))
      (t ; mtmsr clearing MSR[FP] (bit 13, outside EE/RI) -> slow path exits block cleanly
       (setup-base #xB032 pc)
       (put-insns +msr-code+
         (msr-word 'mfmsr :rt 4)
         (msr-word 'rlwinm :rs 4 :ra 5 :sh 0 :mb 19 :me 17) ; clear FP (bit 13 LSB-0 = bit 18 MSB-0)
         (msr-word 'mtmsr :rs 5)
         (msr-word 'addi :rt 3 :ra 3 :si 5)
         (msr-word 'b :li 0 :aa 0 :lk 0))
       (setq sys.gc::*insn-limit* 10)))
    (setq *rec-enabled* mode)
    (sys.gc::gc-run))
  nil)

(defun test-one (case-id label)
  (declare (type u32 case-id) (type string label))
  (let ((cpu sys.gc::*cpu*)
        (r3-ref 0) (r4-ref 0) (r6-ref 0) (r7-ref 0) (msr-ref 0) (srr0-ref 0) (srr1-ref 0) (pc-ref 0))
    (declare (type u32 r3-ref r4-ref r6-ref r7-ref msr-ref srr0-ref srr1-ref pc-ref))
    (run-case case-id 0)
    (setq r3-ref (wrap 32 (aref (isa.ppc::ppu-gpr cpu) 3))
          r4-ref (wrap 32 (aref (isa.ppc::ppu-gpr cpu) 4))
          r6-ref (wrap 32 (aref (isa.ppc::ppu-gpr cpu) 6))
          r7-ref (wrap 32 (aref (isa.ppc::ppu-gpr cpu) 7))
          msr-ref (wrap 32 (ppu-msr cpu))
          srr0-ref (wrap 32 (aref (isa.ppc::ppu-spr cpu) 26))
          srr1-ref (wrap 32 (aref (isa.ppc::ppu-spr cpu) 27))
          pc-ref (wrap 32 (ppu-pc cpu)))
    (let ((ran0 (rec-ran)) (nat0 (rec-ran-native)))
      (declare (type u64 ran0 nat0))
      (run-case case-id 1)
      (check-eq label "r3" (wrap 32 (aref (isa.ppc::ppu-gpr cpu) 3)) r3-ref)
      (check-eq label "r4" (wrap 32 (aref (isa.ppc::ppu-gpr cpu) 4)) r4-ref)
      (check-eq label "r6" (wrap 32 (aref (isa.ppc::ppu-gpr cpu) 6)) r6-ref)
      (check-eq label "r7" (wrap 32 (aref (isa.ppc::ppu-gpr cpu) 7)) r7-ref)
      (check-eq label "msr" (wrap 32 (ppu-msr cpu)) msr-ref)
      (check-eq label "srr0" (wrap 32 (aref (isa.ppc::ppu-spr cpu) 26)) srr0-ref)
      (check-eq label "srr1" (wrap 32 (aref (isa.ppc::ppu-spr cpu) 27)) srr1-ref)
      (check-eq label "pc" (wrap 32 (ppu-pc cpu)) pc-ref)
      (when (= case-id 0)
        (let ((dran (- (rec-ran) ran0)) (dnat (- (rec-ran-native) nat0)))
          (declare (type u64 dran dnat))
          (check-eq label "r3-expect" r3-ref 50)
          (when (< dnat 290)
            (host-write-string "FAIL fast-ee-loop: native count too low ")
            (host-write-udec dnat) (host-write-string "/") (host-write-udec dran) (host-newline)
            (setq *fails* (+ *fails* 1)))
          (when (/= dran dnat)
            (host-write-string "FAIL fast-ee-loop: unexpected fallback ")
            (host-write-udec dnat) (host-write-string "/") (host-write-udec dran) (host-newline)
            (setq *fails* (+ *fails* 1)))))
      (when (= case-id 1)
        (check-eq label "pi-irq-r6" r6-ref 1)
        (check-eq label "pi-irq-r3" r3-ref 99)
        (check-eq label "pi-irq-srr0" srr0-ref (+ #x80000000 +msr-code+ 12)))
      (when (= case-id 2)
        (check-eq label "dec-irq-r6" r6-ref 2)
        (check-eq label "dec-irq-r3" r3-ref 77)
        (check-eq label "dec-irq-srr0" srr0-ref (+ #x80000000 +msr-code+ 12)))
      (when (= case-id 3)
        (check-eq label "pr-mfmsr-r6" r6-ref 3)
        (check-eq label "pr-mfmsr-r4" r4-ref #x12345678)
        (check-eq label "pr-mfmsr-priv" (logand r7-ref #x00040000) #x00040000))
      (when (= case-id 4)
        (check-eq label "pr-mtmsr-r6" r6-ref 3)
        (check-eq label "pr-mtmsr-priv" (logand r7-ref #x00040000) #x00040000))
      (when (= case-id 5)
        (check-eq label "fp-clear-r3" r3-ref 5)
        (check-eq label "fp-clear-msr" msr-ref #x9032))))
  (host-write-string "PASS ") (host-write-string label) (host-newline)
  nil)

(define-entry main "main" ()
  (test-one 0 "fast-ee-loop")
  (test-one 1 "pending-pi-irq")
  (test-one 2 "pending-dec-irq")
  (test-one 3 "user-pr-mfmsr")
  (test-one 4 "user-pr-mtmsr")
  (test-one 5 "mode-bit-fp")
  (host-write-udec *fails*) (host-write-string " failures") (host-newline)
  (if (= *fails* 0) 0 1))
