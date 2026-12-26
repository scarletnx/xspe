;;;; vrfpu.lisp - VR4300 FPU moves, loads, and stores recompiled on x86-64: FR=0, FR=1, CU1=0, mode switches, delay slots.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Differential test of the 10 VR4300 COP1 data-movement instructions (mfc1, dmfc1, mtc1, dmtc1,
;;;; mov.s, mov.d, lwc1, ldc1, swc1, sdc1) against vr4300-step under:
;;;;   1. FR=1 (Status.CU1=1, Status.FR=1): 32 independent 64-bit FPRs, 0 fallbacks;
;;;;   2. FR=0 (Status.CU1=1, Status.FR=0): 16 even pairs, odd 32-bit moves hit high word of n-1,
;;;;      64-bit ops mask to even, mov.* reads fs & 30 and writes fd as numbered, 0 fallbacks;
;;;;   3. CU1=0 (FR=0 and FR=1): every instruction raises CpU with Cause.CE=1 matching interpreter;
;;;;   4. Runtime mtc0 Status toggling FR=0 -> FR=1 -> FR=0 -> CU1=0 -> FR=1 on the same subroutine PC;
;;;;   5. Delay-slot execution (FR=0, FR=1, CU1=0 with Cause.BD=1) and unaligned lwc1/ldc1/swc1/sdc1.

(in-package :rec)

(defconstant +fpu-org+  #x1000)
(defconstant +fpu-sub+  #x1200)
(defconstant +fpu-data+ #x40000)

(defmacro def-fpu-prog (name &rest forms)
  (let ((ws (loop for f in forms collect (apply #'isa-encode 'isa.mips::vr4300 (car f) (cdr f)))))
    `(progn
       (declaim (type (simple-array u32 (,(length ws))) ,name))
       (defparameter ,name (make-array ,(length ws) :element-type '(unsigned-byte 32)
                                       :initial-contents ',ws)))))

;; All 10 COP1 moves/loads/stores on both even and odd FPR numbers, plus r0 sink moves.
;; r29 holds KSEG0 +fpu-data+ (#xFFFFFFFF80040000).
(def-fpu-prog *prog-all10*
  ;; dmtc1 / dmfc1 on even (f2) and odd (f3)
  (isa.mips::dmtc1 :rt 1 :fs 2)
  (isa.mips::dmtc1 :rt 2 :fs 3)
  (isa.mips::dmfc1 :rt 10 :fs 2)
  (isa.mips::dmfc1 :rt 11 :fs 3)
  ;; mtc1 / mfc1 on even (f4) and odd (f5): verify low/high 32-bit insertion and sign-extension
  (isa.mips::dmtc1 :rt 3 :fs 4)
  (isa.mips::mtc1  :rt 4 :fs 4)
  (isa.mips::mtc1  :rt 5 :fs 5)
  (isa.mips::mfc1  :rt 12 :fs 4)
  (isa.mips::mfc1  :rt 13 :fs 5)
  (isa.mips::dmfc1 :rt 14 :fs 4)
  (isa.mips::dmfc1 :rt 15 :fs 5)
  ;; mov.s / mov.d from even (f2) and odd (f3) to f6 / f7
  (isa.mips::mov.s :fd 6 :fs 2)
  (isa.mips::mov.d :fd 7 :fs 3)
  (isa.mips::dmfc1 :rt 16 :fs 6)
  (isa.mips::dmfc1 :rt 17 :fs 7)
  ;; ldc1 / sdc1 on even (f8) and odd (f9)
  (isa.mips::ldc1  :ft 8 :rs 29 :imm 0)
  (isa.mips::ldc1  :ft 9 :rs 29 :imm 8)
  (isa.mips::sdc1  :ft 8 :rs 29 :imm 64)
  (isa.mips::sdc1  :ft 9 :rs 29 :imm 72)
  ;; lwc1 / swc1 on even (f10) and odd (f11): pre-seed f10/f11 first
  (isa.mips::dmtc1 :rt 6 :fs 10)
  (isa.mips::dmtc1 :rt 7 :fs 11)
  (isa.mips::lwc1  :ft 10 :rs 29 :imm 16)
  (isa.mips::lwc1  :ft 11 :rs 29 :imm 20)
  (isa.mips::swc1  :ft 10 :rs 29 :imm 80)
  (isa.mips::swc1  :ft 11 :rs 29 :imm 84)
  ;; r0 destination must stay 0
  (isa.mips::mfc1  :rt 0 :fs 4)
  (isa.mips::dmfc1 :rt 0 :fs 2))

;; One instruction of each of the 10 forms, for CU1=0 CpU trap parity.
(def-fpu-prog *prog-each10*
  (isa.mips::mfc1  :rt 10 :fs 3)
  (isa.mips::dmfc1 :rt 11 :fs 3)
  (isa.mips::mtc1  :rt 1  :fs 3)
  (isa.mips::dmtc1 :rt 2  :fs 3)
  (isa.mips::mov.s :fd 7  :fs 3)
  (isa.mips::mov.d :fd 8  :fs 3)
  (isa.mips::lwc1  :ft 9  :rs 29 :imm 0)
  (isa.mips::ldc1  :ft 10 :rs 29 :imm 8)
  (isa.mips::swc1  :ft 3  :rs 29 :imm 64)
  (isa.mips::sdc1  :ft 4  :rs 29 :imm 72))

;; Shared subroutine at +fpu-sub+ (#x80001200) exercising odd FPR f3 under runtime mtc0 Status flips.
(def-fpu-prog *prog-sub*
  (isa.mips::mtc1  :rt 4 :fs 3)
  (isa.mips::mfc1  :rt 10 :fs 3)
  (isa.mips::lwc1  :ft 3 :rs 29 :imm 20)
  (isa.mips::swc1  :ft 3 :rs 29 :imm 88)
  (isa.mips::mov.s :fd 7 :fs 3)
  (isa.mips::dmfc1 :rt 11 :fs 2)
  (isa.mips::dmfc1 :rt 12 :fs 3)
  (isa.mips::jr    :rs 31)
  (isa.mips::addu  :rd 20 :rs 20 :rt 10))

;; Main driver at +fpu-org+ (#x80001000) calling +fpu-sub+ (#x80001200 -> 26-bit word addr #x480)
;; with FR=0, FR=1, FR=0, CU1=0, FR=1.
;; r21=#x20000000 (CU1=1,FR=0), r22=#x24000000 (CU1=1,FR=1), r23=0 (CU1=0,FR=0).
(def-fpu-prog *prog-switch*
  ;; Call 1: FR=0
  (isa.mips::mtc0  :rt 21 :rd 12)
  (isa.mips::jal   :target #x00000480)
  (isa.mips::addiu :rt 24 :rs 24 :imm 1)
  ;; Call 2: FR=1 on the exact same PC
  (isa.mips::mtc0  :rt 22 :rd 12)
  (isa.mips::jal   :target #x00000480)
  (isa.mips::addiu :rt 24 :rs 24 :imm 10)
  ;; Call 3: back to FR=0 on the exact same PC
  (isa.mips::mtc0  :rt 21 :rd 12)
  (isa.mips::jal   :target #x00000480)
  (isa.mips::addiu :rt 24 :rs 24 :imm 100)
  ;; Call 4: CU1=0 on the exact same PC (first insn of sub raises CpU; handler skips it)
  (isa.mips::mtc0  :rt 23 :rd 12)
  (isa.mips::jal   :target #x00000480)
  (isa.mips::addiu :rt 24 :rs 24 :imm 1000)
  ;; Call 5: back to FR=1
  (isa.mips::mtc0  :rt 22 :rd 12)
  (isa.mips::jal   :target #x00000480)
  (isa.mips::addiu :rt 24 :rs 24 :imm 10000)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0))

;; Delay-slot tests: taken BEQ with mtc1, lwc1, swc1 in the delay slot.
(def-fpu-prog *prog-slots*
  (isa.mips::beq   :rs 0 :rt 0 :offset 2)
  (isa.mips::mtc1  :rt 4 :fs 3)
  (isa.mips::addiu :rt 18 :rs 18 :imm 99)
  (isa.mips::beq   :rs 0 :rt 0 :offset 2)
  (isa.mips::lwc1  :ft 5 :rs 29 :imm 16)
  (isa.mips::addiu :rt 18 :rs 18 :imm 99)
  (isa.mips::beq   :rs 0 :rt 0 :offset 2)
  (isa.mips::swc1  :ft 3 :rs 29 :imm 96)
  (isa.mips::addiu :rt 18 :rs 18 :imm 99)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0))

;; Unaligned lwc1 / ldc1 / swc1 / sdc1 (offset +2): must trap AdEL / AdES matching interpreter.
(def-fpu-prog *prog-unalign*
  (isa.mips::lwc1 :ft 2 :rs 29 :imm 2)
  (isa.mips::ldc1 :ft 4 :rs 29 :imm 4)
  (isa.mips::swc1 :ft 2 :rs 29 :imm 66)
  (isa.mips::sdc1 :ft 4 :rs 29 :imm 76)
  (isa.mips::sll  :rd 0 :rt 0 :sa 0))

(declaim (type isa.mips::mips *fa* *fb*))
(defvar *fa* (isa.mips::make-mips))
(defvar *fb* (isa.mips::make-mips))

(defun fpu-put (base arr)
  (declare (type u32 base))
  (dotimes (i (length arr))
    (isa.mips::mips-bus-write32 (+ base (* 4 i)) (aref arr i)))
  (dotimes (i 8)
    (isa.mips::mips-bus-write32 (+ base (* 4 (+ (length arr) i))) 0))
  nil)

(defun fpu-init (cpu status)
  (declare (type isa.mips::mips cpu) (type u32 status))
  (isa.mips::vr4300-reset cpu)
  (isa.mips::mips-reset cpu (+ #x80000000 +fpu-org+))
  (setf (aref (isa.mips::mips-cop0 cpu) 12) status)
  (dotimes (i 32)
    (setf (aref (isa.mips::mips-gpr cpu) i) 0
          (aref (isa.mips::mips-fpd cpu) i) (wrap 64 (+ #x1122334455667700 (* i #x0101010101010101)))))
  (setf (aref (isa.mips::mips-gpr cpu) 1)  #x1122334455667788
        (aref (isa.mips::mips-gpr cpu) 2)  #x99AABBCCDDEEFF01
        (aref (isa.mips::mips-gpr cpu) 3)  #xCAFEBABE12345678
        (aref (isa.mips::mips-gpr cpu) 4)  #xFFFFFFFF87654321
        (aref (isa.mips::mips-gpr cpu) 5)  #x0000000076543210
        (aref (isa.mips::mips-gpr cpu) 6)  #xAAAA5555BBBB6666
        (aref (isa.mips::mips-gpr cpu) 7)  #xCCCC7777DDDD8888
        (aref (isa.mips::mips-gpr cpu) 21) #x20000000
        (aref (isa.mips::mips-gpr cpu) 22) #x24000000
        (aref (isa.mips::mips-gpr cpu) 23) #x00000000
        (aref (isa.mips::mips-gpr cpu) 29) #xFFFFFFFF80040000)
  (dotimes (i 32)
    (isa.mips::mips-bus-write32 (+ +fpu-data+ (* 4 i)) (wrap 32 (+ #x80102030 (* i #x01030507)))))
  ;; Exception handler at #x80000180: skip faulting instruction (or branch + slot if Cause.BD=1)
  ;; Simplified: increment EPC by 4, record Cause in r25 and EPC in r26, ERET.
  ;; mfc0 k0, Cause (13); addu r25, k0, r0; mfc0 k1, EPC (14); addu r26, k1, r0; addiu k1, k1, 4; mtc0 k1, EPC; eret
  (isa.mips::mips-bus-write32 #x180 #x401A6800) ; mfc0 r26, Cause
  (isa.mips::mips-bus-write32 #x184 #x0340C821) ; addu r25, r26, r0
  (isa.mips::mips-bus-write32 #x188 #x401B7000) ; mfc0 r27, EPC
  (isa.mips::mips-bus-write32 #x18C #x0360D021) ; addu r26, r27, r0
  (isa.mips::mips-bus-write32 #x190 #x277B0004) ; addiu r27, r27, 4
  (isa.mips::mips-bus-write32 #x194 #x409B7000) ; mtc0 r27, EPC
  (isa.mips::mips-bus-write32 #x198 #x42000018) ; eret
  nil)

(defun fpu-mix (h x)
  (declare (type u64 h x))
  (wrap 64 (+ (* h 31) (logxor x (ash h -17)))))

(defun fpu-hash (cpu)
  (declare (type isa.mips::mips cpu))
  (let ((h 0))
    (declare (type u64 h))
    (dotimes (i 32) (setq h (fpu-mix h (aref (isa.mips::mips-gpr cpu) i))))
    (dotimes (i 32) (setq h (fpu-mix h (aref (isa.mips::mips-fpd cpu) i))))
    (setq h (fpu-mix h (aref (isa.mips::mips-cop0 cpu) 12))
          h (fpu-mix h (aref (isa.mips::mips-cop0 cpu) 13))
          h (fpu-mix h (aref (isa.mips::mips-cop0 cpu) 14))
          h (fpu-mix h (isa.mips::mips-pc cpu))
          h (fpu-mix h (isa.mips::mips-npc cpu))
          h (fpu-mix h (isa.mips::mips-nnpc cpu))
          h (fpu-mix h (isa.mips::mips-exc cpu)))
    (dotimes (i 32) (setq h (fpu-mix h (isa.mips::mips-bus-read32 (+ +fpu-data+ (* 4 i))))))
    h))

(defun fpu-run (cpu on status steps)
  (declare (type isa.mips::mips cpu) (type u32 on status steps))
  (let ((n 0))
    (declare (type u32 n))
    (fpu-init cpu status)
    (setq *rec-enabled* on)
    (loop
      (when (>= n steps) (return))
      (setq sys.n64::*budget* (- steps n))
      (setq n (+ n (sys.n64::cpu-steps cpu 1))))
    (setq *rec-enabled* 1)
    n))

(defun fpu-check (label status steps want-zero-fb)
  (declare (type string label) (type u32 status steps want-zero-fb))
  (rec-reset)
  (let ((na (fpu-run *fa* 0 status steps)) (ha (fpu-hash *fa*)))
    (declare (type u32 na) (type u64 ha))
    (rec-reset)
    (let* ((fb0 *rec-fallback*) (nat0 *rec-native*)
           (nb (fpu-run *fb* 1 status steps)) (hb (fpu-hash *fb*))
           (fb (- *rec-fallback* fb0)) (nat (- *rec-native* nat0))
           (ok (and (= na nb) (= ha hb) (or (= want-zero-fb 0) (and (= fb 0) (> nat 0))))))
      (declare (type u32 nb) (type u64 fb0 nat0 hb fb nat))
      (host-write-string label)
      (host-write-string ": ")
      (if ok
          (host-write-string "same")
          (progn
            (host-write-string "DIFFER na=") (host-write-udec na)
            (host-write-string " nb=") (host-write-udec nb)
            (host-write-string " ha=") (host-write-hex ha 16)
            (host-write-string " hb=") (host-write-hex hb 16)
            (host-write-string " nat=") (host-write-udec nat)
            (host-write-string " fb=") (host-write-udec fb)))
      (when (/= want-zero-fb 0)
        (host-write-string " (fallback ") (host-write-udec fb) (host-write-string ")"))
      (host-newline)
      ok)))

(define-entry main "main" ()
  (let ((ok t))
    ;; 1. FR=1: all 10 instructions native (0 fallbacks)
    (fpu-put +fpu-org+ *prog-all10*)
    (unless (fpu-check "all10 FR=1" #x24000000 (length *prog-all10*) 1) (setq ok nil))
    ;; 2. FR=0: all 10 instructions native (0 fallbacks), distinct even/odd half semantics
    (unless (fpu-check "all10 FR=0" #x20000000 (length *prog-all10*) 1) (setq ok nil))
    ;; Confirm FR=0 and FR=1 actually produced distinct architectural states
    (let ((h1 (progn (fpu-run *fa* 0 #x24000000 (length *prog-all10*)) (fpu-hash *fa*)))
          (h0 (progn (fpu-run *fb* 0 #x20000000 (length *prog-all10*)) (fpu-hash *fb*))))
      (declare (type u64 h1 h0))
      (host-write-string "FR=0 vs FR=1 distinct: ")
      (if (/= h0 h1) (host-write-string "yes") (progn (host-write-string "NO") (setq ok nil)))
      (host-newline))
    ;; 3. CU1=0 (FR=0 and FR=1): every one of the 10 instructions raises CpU with Cause.CE=1
    (dotimes (mode 2)
      (let ((st (if (= mode 0) #x00000000 #x04000000)) (same 0))
        (declare (type u32 st same))
        (dotimes (k (length *prog-each10*))
          (isa.mips::mips-bus-write32 +fpu-org+ (aref *prog-each10* k))
          (isa.mips::mips-bus-write32 (+ +fpu-org+ 4) 0)
          (rec-reset)
          (let ((na (fpu-run *fa* 0 st 9)) (ha (fpu-hash *fa*)))
            (rec-reset)
            (let ((nb (fpu-run *fb* 1 st 9)) (hb (fpu-hash *fb*)))
              (when (and (= na nb) (= ha hb)
                         (= (ldb (byte 5 2) (aref (isa.mips::mips-gpr *fb*) 25)) 11)
                         (= (ldb (byte 2 28) (aref (isa.mips::mips-gpr *fb*) 25)) 1))
                (setq same (+ same 1))))))
        (host-write-string (if (= mode 0) "CU1=0 FR=0 CpU: " "CU1=0 FR=1 CpU: "))
        (host-write-udec same) (host-write-string "/10 same") (host-newline)
        (unless (= same 10) (setq ok nil))))
    ;; 4. Runtime mtc0 Status mode switches on the SAME subroutine PC (+fpu-sub+)
    (fpu-put +fpu-org+ *prog-switch*)
    (fpu-put +fpu-sub+ *prog-sub*)
    (unless (fpu-check "runtime mtc0 mode switch" #x20000000 120 0) (setq ok nil))
    ;; 5. Delay-slot execution under FR=1, FR=0, and CU1=0
    (fpu-put +fpu-org+ *prog-slots*)
    (unless (fpu-check "delay slots FR=1" #x24000000 7 1) (setq ok nil))
    (unless (fpu-check "delay slots FR=0" #x20000000 7 1) (setq ok nil))
    (unless (fpu-check "delay slots CU1=0" #x00000000 10 0) (setq ok nil))
    ;; 6. Unaligned lwc1 / ldc1 / swc1 / sdc1 traps under FR=1 and FR=0
    (fpu-put +fpu-org+ *prog-unalign*)
    (unless (fpu-check "unaligned FR=1" #x24000000 32 0) (setq ok nil))
    (unless (fpu-check "unaligned FR=0" #x20000000 32 0) (setq ok nil))
    (if ok 0 1)))

#-ctil (main)
