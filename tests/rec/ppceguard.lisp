;;;; ppceguard.lisp - PowerPC :oea (Gekko) MSR[FP] per-block :entry-guard tests (#6779).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. A link made while MSR[FP]=1 leading into a block with an FP instruction runs 0 instructions
;;;;      of that block when MSR[FP]=0 (leaving instructions before the FP op unrun and pc/npc at block
;;;;      entry), then steps cleanly through the interpreter to trap :cop-unusable on the exact FP op,
;;;;      and re-enters through the same link once MSR[FP]=1 again.
;;;;   2. A linear trace across an unconditional branch whose FP instruction lies in the second traced
;;;;      segment still emits the MSR[FP] entry guard (scanning *REC-TR-WORD*, not contiguous words).
;;;;   3. Behind the MSR[FP] entry guard, planned FP instructions whose only seed is MSR[FP] (fmr) emit
;;;;      zero per-instruction seed checks / trap cold stubs (*REC-TCOLD-N* = 0).

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +org+   #x10000)
  (defconstant +org2+  #x11000)
  (defconstant +tr0+   #x12000)
  (defconstant +tr1+   #x12100)
  (defconstant +elide+ #x13000)
  (defconstant +mtmsr+ #x14000)
  (defconstant +stop+  #x20000)

  (defconstant +msr-fp-on+ #x2032)
  (defconstant +msr-fp-off+ #x0032))

(declaim (type ppu *pa* *pb*))
(defvar *pa* (make-ppu))
(defvar *pb* (make-ppu))

(defmacro put-asm (base &rest insns)
  (let ((b (eval base)))
    `(progn
       ,@(loop for w across (coerce (ppu-assemble insns b) 'vector) for k from 0
               collect `(mem-write 32 ,(+ b (* 4 k)) ,w)))))

(defun reset-cpu (cpu pc msr)
  (declare (type ppu cpu) (type u64 pc) (type u32 msr))
  (dotimes (i 32)
    (setf (aref (ppu-gpr cpu) i) 0
          (aref (ppu-fpr cpu) i) 0))
  (setf (aref (ppu-fpr cpu) 1) #x3FF0000000000000  ; 1.0
        (aref (ppu-fpr cpu) 2) #x4000000000000000  ; 2.0
        (aref (ppu-fpr cpu) 3) #x4008000000000000  ; 3.0
        (ppu-msr cpu) msr
        (ppu-fpscr cpu) 0
        (ppu-hid2 cpu) #xE0000000
        (ppu-pc cpu) pc
        (ppu-npc cpu) pc
        (ppu-exc cpu) 0)
  nil)

(defun test-fp-link ()
  (rec-reset)
  ;; Block 1 (+org+): no FP -> no entry guard. Branches across a 4 KiB page to Block 2 (+org2+).
  (put-asm +org+
           (addi 1 1 1)
           (b #xFFC))
  ;; Block 2 (+org2+): pre-FP addi, then fadd, then branch back to Block 1 (+org+).
  (put-asm +org2+
           (addi 2 2 1)
           (fadd 0 1 2)
           (b #x-1008))
  (reset-cpu *pb* +org+ +msr-fp-on+)
  ;; Warm up and fill both links while MSR[FP] = 1
  (dotimes (i 6) (rec-run-one *pb* #xFFFFFFFFFFFFFFFF 65))
  (setf (ppu-pc *pb*) +org+ (ppu-npc *pb*) +org+)
  (let* ((slot1 (rec-lookup +org+))
         (with (host-code-run-chain (aref *rec-entry* slot1) *pb* 65))
         (r2-before 0) (off 0) (at 0) (kept 0) (trap-pc 0) (trap-exc 0) (then 0))
    (declare (type u32 slot1 with off kept trap-exc then) (type u64 r2-before at trap-pc))
    ;; Clear MSR[FP] and enter Block 1 through the existing link to Block 2
    (setf (ppu-msr *pb*) +msr-fp-off+
          (ppu-pc *pb*) +org+
          (ppu-npc *pb*) +org+
          (ppu-exc *pb*) 0
          r2-before (aref (ppu-gpr *pb*) 2)
          off (host-code-run-chain (aref *rec-entry* slot1) *pb* 65)
          at (ppu-pc *pb*)
          kept (if (and (= r2-before (aref (ppu-gpr *pb*) 2))
                        (= (ppu-npc *pb*) at)
                        (= (ppu-exc *pb*) 0))
                   1 0))
    ;; Step Block 2 in the interpreter: addi r2 runs, then fadd traps :cop-unusable (5)
    (ppu-step *pb*)
    (ppu-step *pb*)
    (setq trap-pc (ppu-pc *pb*)
          trap-exc (ppu-exc *pb*))
    ;; Re-enable MSR[FP] and confirm the same link leads straight back into Block 2
    (setf (ppu-msr *pb*) +msr-fp-on+
          (ppu-exc *pb*) 0
          (ppu-pc *pb*) +org+
          (ppu-npc *pb*) +org+
          then (host-code-run-chain (aref *rec-entry* slot1) *pb* 65))
    (let ((ok (and (= with 65) (= off 2) (= at +org2+) (= kept 1)
                   (= trap-pc (+ +org2+ 4)) (= trap-exc isa.ppc::+exc-fp-unavailable+)
                   (= (aref (ppu-fpr *pb*) 0) #x4008000000000000) ; 1.0 + 2.0 = 3.0
                   (= then 65))))
      (host-write-string "fp-link: with=") (host-write-udec with)
      (host-write-string " off=") (host-write-udec off)
      (host-write-string " kept=") (host-write-udec kept)
      (host-write-string " trap-exc=") (host-write-udec trap-exc)
      (host-write-string " then=") (host-write-udec then)
      (host-write-string (if ok " ok" " WRONG")) (host-newline)
      (unless ok (host-exit-status 1))))
  nil)

(defun test-fp-trace ()
  (rec-reset)
  ;; +tr0+: addi r1, r1, 1; b +tr1+; contiguous word after b is plain addi (NOT FP)
  (put-asm +tr0+
           (addi 1 1 1)
           (b #xFC)
           (addi 9 9 1)
           (addi 9 9 1))
  ;; +tr1+ (same 4 KiB page): addi r2, r2, 1; fadd f0, f1, f2; b +stop+
  (put-asm +tr1+
           (addi 2 2 1)
           (fadd 0 1 2)
           (b #xDEF8))
  (let* ((slot (rec-lookup +tr0+))
         (traced *rec-blk-trace*))
    (declare (type u32 slot) (type u8 traced))
    ;; MSR[FP] = 0: entry guard must fire before instruction 0 (addi r1) runs
    (reset-cpu *pb* +tr0+ +msr-fp-off+)
    (let* ((off (host-code-run-chain (aref *rec-entry* slot) *pb* 65))
           (r1-off (aref (ppu-gpr *pb*) 1))
           (r2-off (aref (ppu-gpr *pb*) 2))
           (pc-off (ppu-pc *pb*)))
      (declare (type u32 off) (type u64 r1-off r2-off pc-off))
      ;; MSR[FP] = 1: trace runs natively and matches interpreter
      (reset-cpu *pa* +tr0+ +msr-fp-on+)
      (dotimes (i 5) (ppu-step *pa*))
      (reset-cpu *pb* +tr0+ +msr-fp-on+)
      (let* ((on (host-code-run-chain (aref *rec-entry* slot) *pb* 65))
             (ok (and (= traced 1) (= off 0) (= r1-off 0) (= r2-off 0) (= pc-off +tr0+)
                      (> on 0)
                      (= (aref (ppu-gpr *pb*) 1) (aref (ppu-gpr *pa*) 1))
                      (= (aref (ppu-gpr *pb*) 2) (aref (ppu-gpr *pa*) 2))
                      (= (aref (ppu-fpr *pb*) 0) (aref (ppu-fpr *pa*) 0))
                      (= (ppu-pc *pb*) +stop+))))
        (host-write-string "fp-trace: traced=") (host-write-udec traced)
        (host-write-string " off=") (host-write-udec off)
        (host-write-string " on=") (host-write-udec on)
        (host-write-string (if ok " ok" " WRONG")) (host-newline)
        (unless ok (host-exit-status 1)))))
  nil)

(defun test-fp-seed-elide ()
  (rec-reset)
  ;; Pure fmr block: only seed is MSR[FP]=1 (no FPSCR seed). Behind the entry guard,
  ;; *rec-tcold-n* must stay 0 (zero per-instruction MSR[FP] checks/stubs) and all 3 insns native.
  (put-asm +elide+
           (fmr 0 1)
           (fmr 4 3)
           (b #xCFF8))
  (let* ((slot (rec-lookup +elide+))
         (tcolds *rec-tcold-n*)
         (mask (aref *rec-mask* slot))
         (len (aref *rec-len* slot)))
    (declare (type u32 slot tcolds len) (type u64 mask))
    (reset-cpu *pb* +elide+ +msr-fp-on+)
    (let* ((ran (host-code-run-chain (aref *rec-entry* slot) *pb* 16))
           (ok (and (= tcolds 0) (= len 3) (= mask 7) (= ran 3)
                    (= (aref (ppu-fpr *pb*) 0) #x3FF0000000000000)
                    (= (aref (ppu-fpr *pb*) 4) #x4008000000000000))))
      (host-write-string "fp-seed-elide: tcolds=") (host-write-udec tcolds)
      (host-write-string " mask=") (host-write-udec mask)
      (host-write-string " ran=") (host-write-udec ran)
      (host-write-string (if ok " ok" " WRONG")) (host-newline)
      (unless ok (host-exit-status 1))))
  nil)

(defun test-fp-mtmsr ()
  (rec-reset)
  ;; mtmsr clears MSR[FP] before fmr on standalone :oea. ppu-ends-block-p must end the block at
  ;; mtmsr so fmr is compiled in a separate guarded block and traps :cop-unusable via rec-run.
  (put-asm +mtmsr+
           (mtmsr 5)
           (fmr 0 1)
           (addi 1 1 1)
           (b #xBFF4))
  (reset-cpu *pb* +mtmsr+ +msr-fp-on+)
  (setf (aref (ppu-gpr *pb*) 5) +msr-fp-off+)
  (let* ((ran (rec-run *pb* +stop+ 16))
         (exc (ppu-exc *pb*))
         (f0 (aref (ppu-fpr *pb*) 0))
         (r1 (aref (ppu-gpr *pb*) 1))
         (ok (and (= ran 2) (= exc 5) (= f0 0) (= r1 0) (= (ppu-msr *pb*) +msr-fp-off+))))
    (host-write-string "fp-mtmsr: ran=") (host-write-udec ran)
    (host-write-string " exc=") (host-write-udec exc)
    (host-write-string (if ok " ok" " WRONG")) (host-newline)
    (unless ok (host-exit-status 1)))
  nil)

(define-entry main "main" ()
  (test-fp-link)
  (test-fp-trace)
  (test-fp-seed-elide)
  (test-fp-mtmsr)
  0)
