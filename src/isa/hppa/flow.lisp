;;;; flow.lisp - PA-RISC unconditional and conditional branches with IAQ delay slots and nullification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.hppa)

(defun hppa-take-branch (cpu target next-space nullify-p)
  "schedule branch to TARGET (in space NEXT-SPACE) after the delay slot; if NULLIFY-P, nullify the delay slot"
  (declare (type hppa cpu) (type u64 target next-space) (type boolean nullify-p))
  (setf (hppa-iaoq-n cpu) target
        (hppa-iasq-n cpu) next-space
        (hppa-branch-taken cpu) 1)
  (when nullify-p
    (setf (hppa-psw cpu) (logior (hppa-psw cpu) +psw-n+)))
  0)

(defun hppa-rel-target (cpu disp)
  "PC-relative PA-RISC branch target: IAOQ_F + 8 + DISP, preserving privilege in bits 1..0"
  (declare (type hppa cpu) (type s64 disp))
  (let* ((f (hppa-iaoq-f cpu))
         (priv (logand f 3))
         (base (logandc2 f 3))
         (tgt (wrap 64 (+ base 8 disp))))
    (declare (type u64 f priv base tgt))
    (logior (logandc2 tgt 3) priv)))

(defun hppa-link-val (cpu)
  "PA-RISC link address: IAOQ_B + 4 (with privilege bits)"
  (declare (type hppa cpu))
  (wrap 64 (+ (hppa-iaoq-b cpu) 4)))

(defun hppa-do-cbranch (cpu disp n taken-p)
  "PA-RISC conditional branch with direction-dependent nullification:
   forward (disp >= 0) with n=1 nullifies delay slot when taken;
   backward (disp < 0) with n=1 nullifies delay slot when not taken."
  (declare (type hppa cpu) (type s64 disp) (type u8 n) (type boolean taken-p))
  (if taken-p
      (hppa-take-branch cpu (hppa-addr-mask (hppa-rel-target cpu disp))
                        (hppa-iasq-b cpu) (and (= n 1) (>= disp 0)))
      (when (and (= n 1) (< disp 0))
        (setf (hppa-psw cpu) (logior (hppa-psw cpu) +psw-n+))))
  0)

;;; ---- unconditional branches ----

(defhppa bl (:doc "Branch and Link")
  (when (/= l 0)
    (hppa-gr-set l (hppa-link-val cpu)))
  (hppa-take-branch cpu (hppa-addr-mask (hppa-rel-target cpu disp))
                    (hppa-iasq-b cpu) (= n 1)))

(defhppa b_gate (:doc "Branch Gateway")
  (when (/= l 0)
    (hppa-gr-set l (hppa-link-val cpu)))
  (let ((target (logandc2 (hppa-addr-mask (hppa-rel-target cpu disp)) 3)))
    (declare (type u64 target))
    (hppa-take-branch cpu target (hppa-iasq-b cpu) (= n 1))))

(defhppa blr (:doc "Branch and Link Register (target = IAOQ_F + 8 + (GR[x] << 3))")
  (let* ((off (wrap 64 (ash (hppa-gr-get x) 3)))
         (priv (logand (hppa-iaoq-f cpu) 3))
         (target (logior (logandc2 (hppa-addr-mask (+ (logandc2 (hppa-iaoq-f cpu) 3) 8 off)) 3) priv)))
    (declare (type u64 off priv target))
    (when (/= l 0)
      (hppa-gr-set l (hppa-link-val cpu)))
    (hppa-take-branch cpu target (hppa-iasq-b cpu) (= n 1))))

(defhppa bv (:doc "Branch Vectored (target = GR[b] + (GR[x] << 3))")
  (let* ((priv (logand (hppa-iaoq-f cpu) 3))
         (raw (hppa-addr-mask (+ (hppa-gr-get b) (ash (hppa-gr-get x) 3))))
         (target (logior (logandc2 raw 3) priv)))
    (declare (type u64 priv raw target))
    (hppa-take-branch cpu target (hppa-iasq-b cpu) (= n 1))))

(defhppa bve (:pa20-only t) (:doc "Branch Vectored External (PA-RISC 2.0)")
  (let* ((priv (logand (hppa-iaoq-f cpu) 3))
         (raw (hppa-addr-mask (hppa-gr-get b)))
         (target (logior (logandc2 raw 3) priv)))
    (declare (type u64 priv raw target))
    (when (/= l 0)
      (hppa-gr-set l (hppa-link-val cpu)))
    (hppa-take-branch cpu target (hppa-iasq-b cpu) (= n 1))))

(defhppa be (:doc "Branch External")
  (let* ((priv (logand (hppa-iaoq-f cpu) 3))
         (raw (hppa-addr-mask (+ (hppa-gr-get b) (wrap 64 disp))))
         (target (logior (logandc2 raw 3) priv))
         (space (aref (hppa-sr cpu) (logand sp 7))))
    (declare (type u64 priv raw target space))
    (when (/= l 0)
      (setf (aref (hppa-sr cpu) 0) (hppa-iasq-b cpu))
      (hppa-gr-set l (hppa-link-val cpu)))
    (hppa-take-branch cpu target space (= n 1))))

(defhppa nopbts (:doc "Branch Target Stack Hint (CLRBTS/POPBTS/PUSHBTS/PUSHNOM)")
  nil)

;;; ---- conditional branches ----

(defun hppa-do-cmpb (cpu in1 in2 c f d n disp)
  "compare IN1 - IN2 and branch conditionally"
  (declare (type hppa cpu) (type u64 in1 in2) (type u8 c f d n) (type s64 disp))
  (let* ((nb (wrap 64 (lognot in2)))
         (res (wrap 64 (+ in1 nb 1)))
         (cb16 (hppa-nibble-carries-add in1 nb 1))
         (carry (if (= d 1) (ldb (byte 1 15) cb16) (ldb (byte 1 7) cb16)))
         (sv (if (= d 1)
                 (if (logbitp 63 (logand (logxor in1 in2) (logxor in1 res))) 1 0)
                 (if (logbitp 31 (logand (logxor in1 in2) (logxor in1 res))) 1 0)))
         (cf (logior (ash (logand c 7) 1) (logand f 1)))
         (taken (hppa-cond-sub cf d res carry sv)))
    (declare (type u64 nb res) (type u16 cb16) (type u8 carry sv cf))
    (hppa-do-cbranch cpu disp n taken))
  0)

(defhppa cmpb (:doc "Compare and Branch")
  (when (and (not (hppa-pa20-p)) (= d 1)) (raise :illegal))
  (hppa-do-cmpb cpu (hppa-gr-get r1) (hppa-gr-get r2) c f d n disp))

(defhppa cmpbi (:doc "Compare Immediate and Branch (i vs r)")
  (when (and (not (hppa-pa20-p)) (= d 1)) (raise :illegal))
  (hppa-do-cmpb cpu (wrap 64 i) (hppa-gr-get r) c f d n disp))

(defun hppa-do-addb (cpu dest-reg in1 in2 c f n disp wide-p)
  "add IN1 + IN2 -> GR[DEST-REG] and branch on add condition"
  (declare (type hppa cpu) (type u8 dest-reg c f n) (type u64 in1 in2) (type boolean wide-p))
  (let* ((d (if (and wide-p (>= c 5)) 1 0))
         (c-eff (if (= d 1) (logand c 3) c))
         (res (wrap 64 (+ in1 in2)))
         (cb16 (hppa-nibble-carries-add in1 in2 0))
         (carry (if (= d 1) (ldb (byte 1 15) cb16) (ldb (byte 1 7) cb16)))
         (sv (if (= d 1)
                 (if (logbitp 63 (logand (logxor res in1) (logxor res in2))) 1 0)
                 (if (logbitp 31 (logand (logxor res in1) (logxor res in2))) 1 0)))
         (cf (logior (ash (logand c-eff 7) 1) (logand f 1)))
         (taken (hppa-cond-add cf d res carry sv)))
    (declare (type u8 d c-eff carry sv cf) (type u64 res) (type u16 cb16))
    (when (/= dest-reg 0)
      (setf (aref (hppa-gr cpu) dest-reg) res))
    (hppa-do-cbranch cpu disp n taken))
  0)

(defhppa addb (:doc "Add and Branch")
  (hppa-do-addb cpu r2 (hppa-gr-get r1) (hppa-gr-get r2) c f n disp (hppa-wide-p))
  (hppa-gr-set r2 (aref (hppa-gr cpu) r2)))

(defhppa addbi (:doc "Add Immediate and Branch")
  (hppa-do-addb cpu r (wrap 64 i) (hppa-gr-get r) c f n disp (hppa-wide-p))
  (hppa-gr-set r (aref (hppa-gr cpu) r)))

(defhppa movb (:doc "Move and Branch")
  (let ((val (hppa-gr-get r1)))
    (declare (type u64 val))
    (hppa-gr-set r2 val)
    (hppa-do-cbranch cpu disp n (hppa-cond-sed c 0 val))))

(defhppa movbi (:doc "Move Immediate and Branch")
  (let ((val (wrap 64 i)))
    (declare (type u64 val))
    (hppa-gr-set r val)
    (hppa-do-cbranch cpu disp n (hppa-cond-sed c 0 val))))

(defhppa bb_sar (:doc "Branch on Bit Variable (bit position in SAR)")
  (let* ((sa (if (= d 1) (hppa-sar) (logior (hppa-sar) 32)))
         (sh (wrap 64 (ash (hppa-gr-get r) sa)))
         (bit-set (logbitp 63 sh))
         (taken (if (= c 0) bit-set (not bit-set))))
    (declare (type u8 sa) (type u64 sh))
    (hppa-do-cbranch cpu disp n taken)))

(defhppa bb_imm (:doc "Branch on Bit Fixed")
  (let* ((bit-be (logior p (if (= d 1) 0 32)))
         (bit-le (- 63 bit-be))
         (bit-set (logbitp bit-le (hppa-gr-get r)))
         (taken (if (= c 0) bit-set (not bit-set))))
    (declare (type u8 bit-be bit-le))
    (hppa-do-cbranch cpu disp n taken)))
