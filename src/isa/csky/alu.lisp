;;;; alu.lisp - C-SKY ABIv1 and ABIv2 integer ALU, comparison, shift, bit, multiply and divide instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

;;; ---- pure arithmetic / bit helpers ----

(defun csky-ff1 (x)
  "Count leading zeros (position of first 1-bit from MSB; 32 if X = 0)."
  (declare (type (unsigned-byte 32) x))
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop while (and (< i 32) (= (logand x (ash 1 (- 31 i))) 0)) do
      (setq i (+ i 1)))
    i))

(defun csky-ff0 (x)
  "Count leading ones (position of first 0-bit from MSB; 32 if X = #xFFFFFFFF)."
  (declare (type (unsigned-byte 32) x))
  (csky-ff1 (logxor x #xFFFFFFFF)))

(defun csky-brev (x)
  "Reverse all 32 bits of X."
  (declare (type (unsigned-byte 32) x))
  (let ((r 0) (i 0))
    (declare (type (unsigned-byte 32) r i))
    (loop while (< i 32) do
      (when (/= (logand (ash x (- i)) 1) 0)
        (setq r (logior r (ash 1 (- 31 i)))))
      (setq i (+ i 1)))
    r))

(defun csky-revb (x)
  "Byte-swap a 32-bit word."
  (declare (type (unsigned-byte 32) x))
  (logior (ash (ldb (byte 8 0) x) 24)
          (ash (ldb (byte 8 8) x) 16)
          (ash (ldb (byte 8 16) x) 8)
          (ldb (byte 8 24) x)))

(defun csky-revh (x)
  "Swap bytes within each 16-bit halfword."
  (declare (type (unsigned-byte 32) x))
  (logior (ash (ldb (byte 8 16) x) 24)
          (ash (ldb (byte 8 24) x) 16)
          (ash (ldb (byte 8 0) x) 8)
          (ldb (byte 8 8) x)))

(defun csky-rotl (x n)
  "Rotate 32-bit X left by (N mod 32) bits."
  (declare (type (unsigned-byte 32) x n))
  (let ((s (logand n 31)))
    (if (= s 0)
        x
        (logior (wrap 32 (ash x s))
                (ash x (- s 32))))))

(defun csky-asr (x n)
  "Arithmetic shift right of 32-bit X by N bits (0..31)."
  (declare (type (unsigned-byte 32) x n))
  (let ((s (logand n 31)))
    (wrap 32 (ash (sext 32 x) (- s)))))

(defun csky-tstnbz-p (x)
  "1 if all four bytes of X are non-zero, else 0."
  (declare (type (unsigned-byte 32) x))
  (if (and (/= (ldb (byte 8 0) x) 0)
           (/= (ldb (byte 8 8) x) 0)
           (/= (ldb (byte 8 16) x) 0)
           (/= (ldb (byte 8 24) x) 0))
      1 0))

(defun csky-sdiv32 (a b)
  "Signed 32-bit truncating division (caller checks B /= 0)."
  (declare (type (unsigned-byte 32) a b))
  (let ((sa (sext 32 a))
        (sb (sext 32 b)))
    (if (and (= a #x80000000) (= b #xFFFFFFFF))
        #x80000000
        (wrap 32 (truncate sa sb)))))

;;; ====================================================================
;;; ABIv1 (CK610) ALU, compare, shift, bit, multiply & divide
;;; ====================================================================

(defcsky v1.addu (:doc "addu rx, ry")
  (set-reg r o0 (wrap 32 (+ (reg r o0) (reg r o1)))))

(defcsky v1.subu (:doc "subu rx, ry")
  (set-reg r o0 (wrap 32 (- (reg r o0) (reg r o1)))))

(defcsky v1.addc (:doc "addc rx, ry")
  (let* ((a (reg r o0)) (b (reg r o1)) (c (cbit))
         (s (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) b) c)))
    (set-reg r o0 (wrap 32 s))
    (set-cbit (>= s #x100000000))))

(defcsky v1.subc (:doc "subc rx, ry")
  (let* ((a (reg r o0)) (b (reg r o1)) (c (cbit))
         (nb (logxor b #xFFFFFFFF))
         (s (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) nb) c)))
    (set-reg r o0 (wrap 32 s))
    (set-cbit (>= s #x100000000))))

(defcsky v1.rsub (:doc "rsub rx, ry")
  (set-reg r o0 (wrap 32 (- (reg r o1) (reg r o0)))))

(defcsky v1.addi (:doc "addi rx, oimm5")
  (set-reg r o0 (wrap 32 (+ (reg r o0) (+ o1 1)))))

(defcsky v1.subi (:doc "subi rx, oimm5")
  (set-reg r o0 (wrap 32 (- (reg r o0) (+ o1 1)))))

(defcsky v1.rsubi (:doc "rsubi rx, imm5")
  (set-reg r o0 (wrap 32 (- o1 (reg r o0)))))

(defcsky v1.neg (:doc "neg rx")
  (set-reg r o0 (wrap 32 (- 0 (reg r o0)))))

(defcsky v1.abs (:doc "abs rx")
  (let ((v (reg r o0)))
    (set-reg r o0 (if (< (sext 32 v) 0) (wrap 32 (- 0 v)) v))))

(defcsky v1.not (:doc "not rx")
  (set-reg r o0 (logxor (reg r o0) #xFFFFFFFF)))

(defcsky v1.and (:doc "and rx, ry")
  (set-reg r o0 (logand (reg r o0) (reg r o1))))

(defcsky v1.andn (:doc "andn rx, ry")
  (set-reg r o0 (logand (reg r o0) (logxor (reg r o1) #xFFFFFFFF))))

(defcsky v1.or (:doc "or rx, ry")
  (set-reg r o0 (logior (reg r o0) (reg r o1))))

(defcsky v1.xor (:doc "xor rx, ry")
  (set-reg r o0 (logxor (reg r o0) (reg r o1))))

(defcsky v1.andi (:doc "andi rx, imm5")
  (set-reg r o0 (logand (reg r o0) o1)))

(defcsky v1.ixh (:doc "ixh rx, ry")
  (set-reg r o0 (wrap 32 (+ (reg r o0) (wrap 32 (ash (reg r o1) 1))))))

(defcsky v1.ixw (:doc "ixw rx, ry")
  (set-reg r o0 (wrap 32 (+ (reg r o0) (wrap 32 (ash (reg r o1) 2))))))

(defcsky v1.mult (:doc "mult rx, ry")
  (set-reg r o0 (wrap 32 (* (the (unsigned-byte 64) (reg r o0))
                            (the (unsigned-byte 64) (reg r o1))))))

(defcsky v1.mulsh (:doc "mulsh rx, ry")
  (let ((a (sext 16 (ldb (byte 16 0) (reg r o0))))
        (b (sext 16 (ldb (byte 16 0) (reg r o1)))))
    (set-reg r o0 (wrap 32 (* a b)))))

(defcsky v1.divu (:doc "divu rx, r1")
  (let ((d (reg r 1)))
    (when (= d 0) (raise :div-zero))
    (set-reg r o0 (wrap 32 (truncate (reg r o0) d)))))

(defcsky v1.divs (:doc "divs rx, r1")
  (let ((d (reg r 1)))
    (when (= d 0) (raise :div-zero))
    (set-reg r o0 (csky-sdiv32 (reg r o0) d))))

;; Comparisons & tests (ABIv1)
(defcsky v1.cmphs (:doc "cmphs rx, ry")
  (set-cbit (>= (reg r o0) (reg r o1))))

(defcsky v1.cmplt (:doc "cmplt rx, ry")
  (set-cbit (< (sext 32 (reg r o0)) (sext 32 (reg r o1)))))

(defcsky v1.cmpne (:doc "cmpne rx, ry")
  (set-cbit (/= (reg r o0) (reg r o1))))

(defcsky v1.tst (:doc "tst rx, ry")
  (set-cbit (/= (logand (reg r o0) (reg r o1)) 0)))

(defcsky v1.tstnbz (:doc "tstnbz rx")
  (set-cbit (= (csky-tstnbz-p (reg r o0)) 1)))

(defcsky v1.cmplti (:doc "cmplti rx, oimm5")
  (set-cbit (< (sext 32 (reg r o0)) (the (signed-byte 32) (+ o1 1)))))

(defcsky v1.cmpnei (:doc "cmpnei rx, imm5")
  (set-cbit (/= (reg r o0) o1)))

(defcsky v1.setc (:doc "setc") (set-cbit t))
(defcsky v1.clrc (:doc "clrc") (set-cbit nil))
(defcsky v1.tstle (:doc "tstle rx") (set-cbit (<= (sext 32 (reg r o0)) 0)))
(defcsky v1.tstne (:doc "tstne rx") (set-cbit (/= (reg r o0) 0)))
(defcsky v1.tstlt (:doc "tstlt rx") (set-cbit (/= (logand (reg r o0) #x80000000) 0)))

;; Conditional moves / inc / dec / clr (ABIv1)
(defcsky v1.mvc (:doc "mvc rx") (set-reg r o0 (cbit)))
(defcsky v1.mvcv (:doc "mvcv rx") (set-reg r o0 (logxor (cbit) 1)))
(defcsky v1.movt (:doc "movt rx, ry") (when (= (cbit) 1) (set-reg r o0 (reg r o1))))
(defcsky v1.movf (:doc "movf rx, ry") (when (= (cbit) 0) (set-reg r o0 (reg r o1))))
(defcsky v1.clrt (:doc "clrt rx") (when (= (cbit) 1) (set-reg r o0 0)))
(defcsky v1.clrf (:doc "clrf rx") (when (= (cbit) 0) (set-reg r o0 0)))
(defcsky v1.inct (:doc "inct rx") (when (= (cbit) 1) (set-reg r o0 (wrap 32 (+ (reg r o0) 1)))))
(defcsky v1.incf (:doc "incf rx") (when (= (cbit) 0) (set-reg r o0 (wrap 32 (+ (reg r o0) 1)))))
(defcsky v1.dect (:doc "dect rx") (when (= (cbit) 1) (set-reg r o0 (wrap 32 (- (reg r o0) 1)))))
(defcsky v1.decf (:doc "decf rx") (when (= (cbit) 0) (set-reg r o0 (wrap 32 (- (reg r o0) 1)))))

(defcsky v1.decgt (:doc "decgt rx")
  (let ((v (wrap 32 (- (reg r o0) 1))))
    (set-reg r o0 v)
    (set-cbit (> (sext 32 v) 0))))

(defcsky v1.declt (:doc "declt rx")
  (let ((v (wrap 32 (- (reg r o0) 1))))
    (set-reg r o0 v)
    (set-cbit (< (sext 32 v) 0))))

(defcsky v1.decne (:doc "decne rx")
  (let ((v (wrap 32 (- (reg r o0) 1))))
    (set-reg r o0 v)
    (set-cbit (/= v 0))))

;; Shifts, rotates, bit & byte ops (ABIv1)
(defcsky v1.lsl (:doc "lsl rx, ry")
  (let ((s (logand (reg r o1) 31)))
    (set-reg r o0 (wrap 32 (ash (reg r o0) s)))))

(defcsky v1.lsr (:doc "lsr rx, ry")
  (let ((s (logand (reg r o1) 31)))
    (set-reg r o0 (ash (reg r o0) (- s)))))

(defcsky v1.asr (:doc "asr rx, ry")
  (set-reg r o0 (csky-asr (reg r o0) (reg r o1))))

(defcsky v1.lsli (:doc "lsli rx, imm5")
  (set-reg r o0 (wrap 32 (ash (reg r o0) o1))))

(defcsky v1.lsri (:doc "lsri rx, imm5")
  (set-reg r o0 (ash (reg r o0) (- o1))))

(defcsky v1.asri (:doc "asri rx, imm5")
  (set-reg r o0 (csky-asr (reg r o0) o1)))

(defcsky v1.rotli (:doc "rotli rx, imm5")
  (set-reg r o0 (csky-rotl (reg r o0) o1)))

(defcsky v1.lslc (:doc "lslc rx, 1")
  (let ((v (reg r o0)))
    (set-cbit (/= (logand v #x80000000) 0))
    (set-reg r o0 (wrap 32 (ash v 1)))))

(defcsky v1.lsrc (:doc "lsrc rx, 1")
  (let ((v (reg r o0)))
    (set-cbit (/= (logand v 1) 0))
    (set-reg r o0 (ash v -1))))

(defcsky v1.asrc (:doc "asrc rx, 1")
  (let ((v (reg r o0)))
    (set-cbit (/= (logand v 1) 0))
    (set-reg r o0 (csky-asr v 1))))

(defcsky v1.xsr (:doc "xsr rx, 1")
  (let ((v (reg r o0)) (c (cbit)))
    (set-cbit (/= (logand v 1) 0))
    (set-reg r o0 (logior (ash c 31) (ash v -1)))))

(defcsky v1.bclri (:doc "bclri rx, imm5")
  (set-reg r o0 (logand (reg r o0) (logxor #xFFFFFFFF (ash 1 o1)))))

(defcsky v1.bseti (:doc "bseti rx, imm5")
  (set-reg r o0 (logior (reg r o0) (ash 1 o1))))

(defcsky v1.btsti (:doc "btsti rx, imm5")
  (set-cbit (/= (logand (reg r o0) (ash 1 o1)) 0)))

(defcsky v1.bgeni (:doc "bgeni rx, imm5")
  (set-reg r o0 (ash 1 o1)))

(defcsky v1.bgenr (:doc "bgenr rx, ry")
  (let ((s (reg r o1)))
    (set-reg r o0 (if (>= s 32) 0 (ash 1 s)))))

(defcsky v1.bmaski (:doc "bmaski rx, imm5")
  (set-reg r o0 (if (= o1 0) #xFFFFFFFF (1- (ash 1 o1)))))

(defcsky v1.ff1 (:doc "ff1 rx") (set-reg r o0 (csky-ff1 (reg r o0))))
(defcsky v1.brev (:doc "brev rx") (set-reg r o0 (csky-brev (reg r o0))))
(defcsky v1.zextb (:doc "zextb rx") (set-reg r o0 (logand (reg r o0) #xFF)))
(defcsky v1.zexth (:doc "zexth rx") (set-reg r o0 (logand (reg r o0) #xFFFF)))
(defcsky v1.sextb (:doc "sextb rx") (set-reg r o0 (wrap 32 (sext 8 (logand (reg r o0) #xFF)))))
(defcsky v1.sexth (:doc "sexth rx") (set-reg r o0 (wrap 32 (sext 16 (logand (reg r o0) #xFFFF)))))

(defcsky v1.xtrb0 (:doc "xtrb0 r1, rx")
  (let ((b (ldb (byte 8 0) (reg r o0)))) (set-reg r 1 b) (set-cbit (/= b 0))))
(defcsky v1.xtrb1 (:doc "xtrb1 r1, rx")
  (let ((b (ldb (byte 8 8) (reg r o0)))) (set-reg r 1 b) (set-cbit (/= b 0))))
(defcsky v1.xtrb2 (:doc "xtrb2 r1, rx")
  (let ((b (ldb (byte 8 16) (reg r o0)))) (set-reg r 1 b) (set-cbit (/= b 0))))
(defcsky v1.xtrb3 (:doc "xtrb3 r1, rx")
  (let ((b (ldb (byte 8 24) (reg r o0)))) (set-reg r 1 b) (set-cbit (/= b 0))))

;;; ====================================================================
;;; ABIv2 (CK801..CK860) ALU, compare, shift, bit, multiply & divide
;;; ====================================================================

;; Add / sub / carry / immediates
(defcsky addu.16 (:doc "addu16 rx, ry")
  (set-reg r o0 (wrap 32 (+ (reg r o0) (reg r o1)))))

(defcsky addu.16.2 (:doc "addu16 rz, rx, ry")
  (set-reg r o0 (wrap 32 (+ (reg r o1) (reg r o2)))))

(defcsky addu.32 (:doc "addu32 rz, rx, ry")
  (set-reg r o0 (wrap 32 (+ (reg r o1) (reg r o2)))))

(defcsky subu.16 (:doc "subu16 rx, ry")
  (set-reg r o0 (wrap 32 (- (reg r o0) (reg r o1)))))

(defcsky subu.16.2 (:doc "subu16 rz, rx, ry")
  (set-reg r o0 (wrap 32 (- (reg r o1) (reg r o2)))))

(defcsky subu.32 (:doc "subu32 rz, rx, ry")
  (set-reg r o0 (wrap 32 (- (reg r o1) (reg r o2)))))

(defcsky addc.16 (:doc "addc16 rx, ry")
  (let* ((a (reg r o0)) (b (reg r o1)) (c (cbit))
         (s (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) b) c)))
    (set-reg r o0 (wrap 32 s))
    (set-cbit (>= s #x100000000))))

(defcsky addc.32 (:doc "addc32 rz, rx, ry")
  (let* ((a (reg r o1)) (b (reg r o2)) (c (cbit))
         (s (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) b) c)))
    (set-reg r o0 (wrap 32 s))
    (set-cbit (>= s #x100000000))))

(defcsky subc.16 (:doc "subc16 rx, ry")
  (let* ((a (reg r o0)) (b (reg r o1)) (c (cbit))
         (nb (logxor b #xFFFFFFFF))
         (s (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) nb) c)))
    (set-reg r o0 (wrap 32 s))
    (set-cbit (>= s #x100000000))))

(defcsky subc.32 (:doc "subc32 rz, rx, ry")
  (let* ((a (reg r o1)) (b (reg r o2)) (c (cbit))
         (nb (logxor b #xFFFFFFFF))
         (s (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) nb) c)))
    (set-reg r o0 (wrap 32 s))
    (set-cbit (>= s #x100000000))))

(defcsky addi.16 (:doc "addi16 rx, oimm8")
  (set-reg r o0 (wrap 32 (+ (reg r o0) (+ o1 1)))))

(defcsky addi.16.2 (:doc "addi16 rz, rx, oimm3")
  (set-reg r o0 (wrap 32 (+ (reg r o1) (+ o2 1)))))

(defcsky addi.16.3 (:doc "addi16 rz, sp, imm8<<2")
  (set-reg r o0 (wrap 32 (+ (reg r 14) (ash o1 2)))))

(defcsky addi.16.4 (:doc "addi16 sp, sp, imm7<<2")
  (let ((imm (logior (ash o0a 5) o0b)))
    (set-reg r 14 (wrap 32 (+ (reg r 14) (ash imm 2))))))

(defcsky addi.32 (:doc "addi32 rz, rx, oimm12")
  (set-reg r o0 (wrap 32 (+ (reg r o1) (+ o2 1)))))

(defcsky addi.32.2 (:doc "addi32 rz, r28, oimm18")
  (set-reg r o0 (wrap 32 (+ (reg r 28) (+ o1 1)))))

(defcsky subi.16 (:doc "subi16 rx, oimm8")
  (set-reg r o0 (wrap 32 (- (reg r o0) (+ o1 1)))))

(defcsky subi.16.2 (:doc "subi16 rz, rx, oimm3")
  (set-reg r o0 (wrap 32 (- (reg r o1) (+ o2 1)))))

(defcsky subi.16.3 (:doc "subi16 sp, sp, imm7<<2")
  (let ((imm (logior (ash o0a 5) o0b)))
    (set-reg r 14 (wrap 32 (- (reg r 14) (ash imm 2))))))

(defcsky subi.32 (:doc "subi32 rz, rx, oimm12")
  (set-reg r o0 (wrap 32 (- (reg r o1) (+ o2 1)))))

;; Logical & immediate logical (ABIv2)
(defcsky and.16 (:doc "and16 rx, ry") (set-reg r o0 (logand (reg r o0) (reg r o1))))
(defcsky and.32 (:doc "and32 rz, rx, ry") (set-reg r o0 (logand (reg r o1) (reg r o2))))
(defcsky andn.16 (:doc "andn16 rx, ry") (set-reg r o0 (logand (reg r o0) (logxor (reg r o1) #xFFFFFFFF))))
(defcsky andn.32 (:doc "andn32 rz, rx, ry") (set-reg r o0 (logand (reg r o1) (logxor (reg r o2) #xFFFFFFFF))))
(defcsky or.16 (:doc "or16 rx, ry") (set-reg r o0 (logior (reg r o0) (reg r o1))))
(defcsky or.32 (:doc "or32 rz, rx, ry") (set-reg r o0 (logior (reg r o1) (reg r o2))))
(defcsky xor.16 (:doc "xor16 rx, ry") (set-reg r o0 (logxor (reg r o0) (reg r o1))))
(defcsky xor.32 (:doc "xor32 rz, rx, ry") (set-reg r o0 (logxor (reg r o1) (reg r o2))))
(defcsky nor.16 (:doc "nor16 rx, ry") (set-reg r o0 (logxor (logior (reg r o0) (reg r o1)) #xFFFFFFFF)))
(defcsky nor.32 (:doc "nor32 rz, rx, ry") (set-reg r o0 (logxor (logior (reg r o1) (reg r o2)) #xFFFFFFFF)))
(defcsky andi.32 (:doc "andi32 rz, rx, imm12") (set-reg r o0 (logand (reg r o1) o2)))
(defcsky andni.32 (:doc "andni32 rz, rx, imm12") (set-reg r o0 (logand (reg r o1) (logxor o2 #xFFFFFFFF))))
(defcsky xori.32 (:doc "xori32 rz, rx, imm12") (set-reg r o0 (logxor (reg r o1) o2)))
(defcsky ori.32 (:doc "ori32 rz, rx, imm16") (set-reg r o0 (logior (reg r o1) o2)))

;; Indexed add, abs, multiply & divide (ABIv2)
(defcsky abs.32 (:doc "abs32 rz, rx")
  (let ((v (reg r o1)))
    (set-reg r o0 (if (< (sext 32 v) 0) (wrap 32 (- 0 v)) v))))

(defcsky ixh.32 (:doc "ixh32 rz, rx, ry")
  (set-reg r o0 (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2) 1))))))
(defcsky ixw.32 (:doc "ixw32 rz, rx, ry")
  (set-reg r o0 (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2) 2))))))
(defcsky ixd.32 (:doc "ixd32 rz, rx, ry")
  (set-reg r o0 (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2) 3))))))

(defcsky mult.16 (:doc "mult16 rx, ry")
  (set-reg r o0 (wrap 32 (* (the (unsigned-byte 64) (reg r o0))
                            (the (unsigned-byte 64) (reg r o1))))))
(defcsky mult.32 (:doc "mult32 rz, rx, ry")
  (set-reg r o0 (wrap 32 (* (the (unsigned-byte 64) (reg r o1))
                            (the (unsigned-byte 64) (reg r o2))))))
(defcsky mulsh.16 (:doc "mulsh16 rx, ry")
  (let ((a (sext 16 (ldb (byte 16 0) (reg r o0))))
        (b (sext 16 (ldb (byte 16 0) (reg r o1)))))
    (set-reg r o0 (wrap 32 (* a b)))))
(defcsky mulsh.32 (:doc "mulsh32 rz, rx, ry")
  (let ((a (sext 16 (ldb (byte 16 0) (reg r o1))))
        (b (sext 16 (ldb (byte 16 0) (reg r o2)))))
    (set-reg r o0 (wrap 32 (* a b)))))

(defcsky divu.32 (:doc "divu32 rz, rx, ry")
  (let ((d (reg r o2)))
    (when (= d 0) (raise :div-zero))
    (set-reg r o0 (wrap 32 (truncate (reg r o1) d)))))

(defcsky divs.32 (:doc "divs32 rz, rx, ry")
  (let ((d (reg r o2)))
    (when (= d 0) (raise :div-zero))
    (set-reg r o0 (csky-sdiv32 (reg r o1) d))))

;; CK860/803R3 32x32->64 / 32-bit multiply & divide extensions
(defcsky mul.u32.32 (:doc "mul.u32 rz, rx, ry (pair rz:rz+1)")
  (let ((p (* (the (unsigned-byte 64) (reg r o1)) (the (unsigned-byte 64) (reg r o2)))))
    (set-reg r o0 (ldb (byte 32 0) p))
    (set-reg r (logand (+ o0 1) 31) (ldb (byte 32 32) p))))

(defcsky mul.s32.32 (:doc "mul.s32 rz, rx, ry (pair rz:rz+1)")
  (let* ((a (sext 32 (reg r o1))) (b (sext 32 (reg r o2)))
         (p (wrap 64 (* a b))))
    (set-reg r o0 (ldb (byte 32 0) p))
    (set-reg r (logand (+ o0 1) 31) (ldb (byte 32 32) p))))

(defcsky mula.32.l.32 (:doc "mula.32.l rz, rx, ry")
  (set-reg r o0 (wrap 32 (+ (reg r o0)
                            (wrap 32 (* (the (unsigned-byte 64) (reg r o1))
                                        (the (unsigned-byte 64) (reg r o2))))))))

(defcsky divul.32 (:doc "divul rz, rx, ry")
  (let ((d (reg r o2)))
    (when (= d 0) (raise :div-zero))
    (set-reg r o0 (wrap 32 (truncate (reg r o1) d)))))

(defcsky divsl.32 (:doc "divsl rz, rx, ry")
  (let ((d (reg r o2)))
    (when (= d 0) (raise :div-zero))
    (set-reg r o0 (csky-sdiv32 (reg r o1) d))))

;; Comparisons & tests (ABIv2)
(defcsky cmphs.16 (:doc "cmphs16 rx, ry") (set-cbit (>= (reg r o0) (reg r o1))))
(defcsky cmphs.32 (:doc "cmphs32 rx, ry") (set-cbit (>= (reg r o0) (reg r o1))))
(defcsky cmplt.16 (:doc "cmplt16 rx, ry") (set-cbit (< (sext 32 (reg r o0)) (sext 32 (reg r o1)))))
(defcsky cmplt.32 (:doc "cmplt32 rx, ry") (set-cbit (< (sext 32 (reg r o0)) (sext 32 (reg r o1)))))
(defcsky cmpne.16 (:doc "cmpne16 rx, ry") (set-cbit (/= (reg r o0) (reg r o1))))
(defcsky cmpne.32 (:doc "cmpne32 rx, ry") (set-cbit (/= (reg r o0) (reg r o1))))
(defcsky cmphsi.16 (:doc "cmphsi16 rx, oimm5") (set-cbit (>= (reg r o0) (+ o1 1))))
(defcsky cmphsi.32 (:doc "cmphsi32 rx, oimm16") (set-cbit (>= (reg r o0) (+ o1 1))))
(defcsky cmplti.16 (:doc "cmplti16 rx, oimm5") (set-cbit (< (sext 32 (reg r o0)) (the (signed-byte 32) (+ o1 1)))))
(defcsky cmplti.32 (:doc "cmplti32 rx, oimm16") (set-cbit (< (sext 32 (reg r o0)) (the (signed-byte 32) (+ o1 1)))))
(defcsky cmpnei.16 (:doc "cmpnei16 rx, imm5") (set-cbit (/= (reg r o0) o1)))
(defcsky cmpnei.32 (:doc "cmpnei32 rx, imm16") (set-cbit (/= (reg r o0) o1)))
(defcsky tst.16 (:doc "tst16 rx, ry") (set-cbit (/= (logand (reg r o0) (reg r o1)) 0)))
(defcsky tst.32 (:doc "tst32 rx, ry") (set-cbit (/= (logand (reg r o0) (reg r o1)) 0)))
(defcsky tstnbz.16 (:doc "tstnbz16 rx") (set-cbit (= (csky-tstnbz-p (reg r o0)) 1)))
(defcsky tstnbz.32 (:doc "tstnbz32 rx") (set-cbit (= (csky-tstnbz-p (reg r o0)) 1)))
(defcsky setc.16 (:doc "setc16") (set-cbit t))
(defcsky clrc.16 (:doc "clrc16") (set-cbit nil))
(defcsky tstle.16 (:doc "tstle16 rx") (set-cbit (<= (sext 32 (reg r o0)) 0)))
(defcsky tstle.32 (:doc "tstle32 rx") (set-cbit (<= (sext 32 (reg r o0)) 0)))
(defcsky tstne.16 (:doc "tstne16 rx") (set-cbit (/= (reg r o0) 0)))
(defcsky tstne.32 (:doc "tstne32 rx") (set-cbit (/= (reg r o0) 0)))
(defcsky tstlt.32 (:doc "tstlt32 rx") (set-cbit (/= (logand (reg r o0) #x80000000) 0)))

;; Conditional ops (ABIv2)
(defcsky mvc.32 (:doc "mvc32 rz") (set-reg r o0 (cbit)))
(defcsky mvcv.16 (:doc "mvcv16 rz") (set-reg r o0 (logxor (cbit) 1)))
(defcsky mvcv.32 (:doc "mvcv32 rz") (set-reg r o0 (logxor (cbit) 1)))
(defcsky movt.32 (:doc "movt32 rz, rx") (when (= (cbit) 1) (set-reg r o0 (reg r o1))))
(defcsky movf.32 (:doc "movf32 rz, rx") (when (= (cbit) 0) (set-reg r o0 (reg r o1))))
(defcsky clrt.32 (:doc "clrt32 rz") (when (= (cbit) 1) (set-reg r o0 0)))
(defcsky clrf.32 (:doc "clrf32 rz") (when (= (cbit) 0) (set-reg r o0 0)))
(defcsky inct.32 (:doc "inct32 rz, rx, imm5") (when (= (cbit) 1) (set-reg r o0 (wrap 32 (+ (reg r o1) o2)))))
(defcsky incf.32 (:doc "incf32 rz, rx, imm5") (when (= (cbit) 0) (set-reg r o0 (wrap 32 (+ (reg r o1) o2)))))
(defcsky dect.32 (:doc "dect32 rz, rx, imm5") (when (= (cbit) 1) (set-reg r o0 (wrap 32 (- (reg r o1) o2)))))
(defcsky decf.32 (:doc "decf32 rz, rx, imm5") (when (= (cbit) 0) (set-reg r o0 (wrap 32 (- (reg r o1) o2)))))

(defcsky decgt.32 (:doc "decgt32 rz, rx, imm5")
  (let ((v (wrap 32 (- (reg r o1) o2))))
    (set-reg r o0 v)
    (set-cbit (> (sext 32 v) 0))))
(defcsky declt.32 (:doc "declt32 rz, rx, imm5")
  (let ((v (wrap 32 (- (reg r o1) o2))))
    (set-reg r o0 v)
    (set-cbit (< (sext 32 v) 0))))
(defcsky decne.32 (:doc "decne32 rz, rx, imm5")
  (let ((v (wrap 32 (- (reg r o1) o2))))
    (set-reg r o0 v)
    (set-cbit (/= v 0))))

;; Shifts, rotates, bit & byte ops (ABIv2)
(defcsky lsl.16 (:doc "lsl16 rx, ry") (set-reg r o0 (wrap 32 (ash (reg r o0) (logand (reg r o1) 31)))))
(defcsky lsl.32 (:doc "lsl32 rz, rx, ry") (set-reg r o0 (wrap 32 (ash (reg r o1) (logand (reg r o2) 31)))))
(defcsky lsr.16 (:doc "lsr16 rx, ry") (set-reg r o0 (ash (reg r o0) (- (logand (reg r o1) 31)))))
(defcsky lsr.32 (:doc "lsr32 rz, rx, ry") (set-reg r o0 (ash (reg r o1) (- (logand (reg r o2) 31)))))
(defcsky asr.16 (:doc "asr16 rx, ry") (set-reg r o0 (csky-asr (reg r o0) (reg r o1))))
(defcsky asr.32 (:doc "asr32 rz, rx, ry") (set-reg r o0 (csky-asr (reg r o1) (reg r o2))))
(defcsky rotl.16 (:doc "rotl16 rx, ry") (set-reg r o0 (csky-rotl (reg r o0) (reg r o1))))
(defcsky rotl.32 (:doc "rotl32 rz, rx, ry") (set-reg r o0 (csky-rotl (reg r o1) (reg r o2))))

(defcsky lsli.16 (:doc "lsli16 rz, rx, imm5") (set-reg r o0 (wrap 32 (ash (reg r o1) o2))))
(defcsky lsli.32 (:doc "lsli32 rz, rx, imm5") (set-reg r o0 (wrap 32 (ash (reg r o1) o2))))
(defcsky lsri.16 (:doc "lsri16 rz, rx, imm5") (set-reg r o0 (ash (reg r o1) (- o2))))
(defcsky lsri.32 (:doc "lsri32 rz, rx, imm5") (set-reg r o0 (ash (reg r o1) (- o2))))
(defcsky asri.16 (:doc "asri16 rz, rx, imm5") (set-reg r o0 (csky-asr (reg r o1) o2)))
(defcsky asri.32 (:doc "asri32 rz, rx, imm5") (set-reg r o0 (csky-asr (reg r o1) o2)))
(defcsky rotli.32 (:doc "rotli32 rz, rx, imm5") (set-reg r o0 (csky-rotl (reg r o1) o2)))

(defcsky lslc.32 (:doc "lslc32 rz, rx, oimm5")
  (let ((v (reg r o1)) (n (+ o2 1)))
    (set-cbit (/= (logand (ash v (- (- 32 n))) 1) 0))
    (set-reg r o0 (if (= n 32) 0 (wrap 32 (ash v n))))))

(defcsky lsrc.32 (:doc "lsrc32 rz, rx, oimm5")
  (let ((v (reg r o1)) (n (+ o2 1)))
    (set-cbit (/= (logand (ash v (- 1 n)) 1) 0))
    (set-reg r o0 (if (= n 32) 0 (ash v (- n))))))

(defcsky asrc.32 (:doc "asrc32 rz, rx, oimm5")
  (let ((v (reg r o1)) (n (+ o2 1)))
    (set-cbit (/= (logand (ash v (- 1 n)) 1) 0))
    (set-reg r o0 (if (= n 32) (if (< (sext 32 v) 0) #xFFFFFFFF 0) (csky-asr v n)))))

(defcsky xsr.32 (:doc "xsr32 rz, rx, oimm5")
  (let ((v (reg r o1)) (c (cbit)))
    (set-cbit (/= (logand v 1) 0))
    (set-reg r o0 (logior (ash c 31) (ash v -1)))))

(defcsky bclri.16 (:doc "bclri16 rx, imm5")
  (set-reg r o0 (logand (reg r o0) (logxor #xFFFFFFFF (ash 1 o1)))))
(defcsky bclri.32 (:doc "bclri32 rz, rx, imm5")
  (set-reg r o0 (logand (reg r o1) (logxor #xFFFFFFFF (ash 1 o2)))))
(defcsky bseti.16 (:doc "bseti16 rx, imm5")
  (set-reg r o0 (logior (reg r o0) (ash 1 o1))))
(defcsky bseti.32 (:doc "bseti32 rz, rx, imm5")
  (set-reg r o0 (logior (reg r o1) (ash 1 o2))))
(defcsky btsti.16 (:doc "btsti16 rx, imm5")
  (set-cbit (/= (logand (reg r o0) (ash 1 o1)) 0)))
(defcsky btsti.32 (:doc "btsti32 rx, imm5")
  (set-cbit (/= (logand (reg r o0) (ash 1 o1)) 0)))

(defcsky bgenr.32 (:doc "bgenr32 rz, rx")
  (let ((s (reg r o1)))
    (set-reg r o0 (if (>= s 32) 0 (ash 1 s)))))

(defcsky bmaski.32 (:doc "bmaski32 rz, oimm5")
  (let ((n (+ o1 1)))
    (set-reg r o0 (if (>= n 32) #xFFFFFFFF (1- (ash 1 n))))))

(defcsky ff0.32 (:doc "ff0 rz, rx") (set-reg r o0 (csky-ff0 (reg r o1))))
(defcsky ff1.32 (:doc "ff1 rz, rx") (set-reg r o0 (csky-ff1 (reg r o1))))
(defcsky brev.32 (:doc "brev rz, rx") (set-reg r o0 (csky-brev (reg r o1))))
(defcsky revb.16 (:doc "revb16 rz, rx") (set-reg r o0 (csky-revb (reg r o1))))
(defcsky revb.32 (:doc "revb32 rz, rx") (set-reg r o0 (csky-revb (reg r o1))))
(defcsky revh.16 (:doc "revh16 rz, rx") (set-reg r o0 (csky-revh (reg r o1))))
(defcsky revh.32 (:doc "revh32 rz, rx") (set-reg r o0 (csky-revh (reg r o1))))

(defcsky xtrb0.32 (:doc "xtrb0 rz, rx") (set-reg r o0 (ldb (byte 8 0) (reg r o1))))
(defcsky xtrb1.32 (:doc "xtrb1 rz, rx") (set-reg r o0 (ldb (byte 8 8) (reg r o1))))
(defcsky xtrb2.32 (:doc "xtrb2 rz, rx") (set-reg r o0 (ldb (byte 8 16) (reg r o1))))
(defcsky xtrb3.32 (:doc "xtrb3 rz, rx") (set-reg r o0 (ldb (byte 8 24) (reg r o1))))

(defcsky zextb.16 (:doc "zextb16 rz, rx") (set-reg r o0 (logand (reg r o1) #xFF)))
(defcsky zextb.32 (:doc "zextb32 rz, rx") (set-reg r o0 (logand (reg r o1) #xFF)))
(defcsky zexth.16 (:doc "zexth16 rz, rx") (set-reg r o0 (logand (reg r o1) #xFFFF)))
(defcsky zexth.32 (:doc "zexth32 rz, rx") (set-reg r o0 (logand (reg r o1) #xFFFF)))
(defcsky sextb.16 (:doc "sextb16 rz, rx") (set-reg r o0 (wrap 32 (sext 8 (logand (reg r o1) #xFF)))))
(defcsky sextb.32 (:doc "sextb32 rz, rx") (set-reg r o0 (wrap 32 (sext 8 (logand (reg r o1) #xFF)))))
(defcsky sexth.16 (:doc "sexth16 rz, rx") (set-reg r o0 (wrap 32 (sext 16 (logand (reg r o1) #xFFFF)))))
(defcsky sexth.32 (:doc "sexth32 rz, rx") (set-reg r o0 (wrap 32 (sext 16 (logand (reg r o1) #xFFFF)))))

(defcsky zext.32 (:doc "zext rz, rx, msb, lsb")
  (let* ((msb o2) (lsb o3)
         (w (+ (- msb lsb) 1))
         (shifted (ash (reg r o1) (- lsb)))
         (mask (if (>= w 32) #xFFFFFFFF (1- (ash 1 w)))))
    (set-reg r o0 (logand shifted mask))))

(defcsky sext.32 (:doc "sext rz, rx, msb, lsb")
  (let* ((msb o2) (lsb o3)
         (w (+ (- msb lsb) 1))
         (shifted (ash (reg r o1) (- lsb)))
         (mask (if (>= w 32) #xFFFFFFFF (1- (ash 1 w))))
         (val (logand shifted mask)))
    (if (and (< w 32) (/= (logand val (ash 1 (- w 1))) 0))
        (set-reg r o0 (logior val (logxor #xFFFFFFFF mask)))
        (set-reg r o0 val))))

(defcsky ins.32 (:doc "ins rz, rx, msb-lsb, lsb")
  (let* ((w (+ o2 1)) (lsb o3)
         (mask (if (>= w 32) #xFFFFFFFF (1- (ash 1 w))))
         (shifted-mask (wrap 32 (ash mask lsb)))
         (bits (wrap 32 (ash (logand (reg r o1) mask) lsb))))
    (set-reg r o0 (logior (logand (reg r o0) (logxor #xFFFFFFFF shifted-mask)) bits))))
