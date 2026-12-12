;;;; alu.lisp - Altera/Intel Nios II (R1 & R2/CDX) integer ALU, shifts, compares, mul/div and BMU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nios2)

;;; ---- 32-bit R1 & R2 shared arithmetic & logical ----------------------------

(defnios2 add     (:doc "ADD rC, rA, rB")             (set-r c (+ (gr a) (gr b))))
(defnios2 addi    (:doc "ADDI rB, rA, imm16s")        (set-r b (+ (gr a) (sext 16 imm16))))
(defnios2 sub     (:doc "SUB rC, rA, rB")             (set-r c (- (gr a) (gr b))))

(defnios2 and     (:doc "AND rC, rA, rB")             (set-r c (logand (gr a) (gr b))))
(defnios2 andi    (:doc "ANDI rB, rA, imm16u")        (set-r b (logand (gr a) imm16)))
(defnios2 andhi   (:doc "ANDHI rB, rA, imm16u")       (set-r b (logand (gr a) (ash imm16 16))))
(defnios2 or      (:doc "OR rC, rA, rB")              (set-r c (logior (gr a) (gr b))))
(defnios2 ori     (:doc "ORI rB, rA, imm16u")         (set-r b (logior (gr a) imm16)))
(defnios2 orhi    (:doc "ORHI rB, rA, imm16u")        (set-r b (logior (gr a) (ash imm16 16))))
(defnios2 xor     (:doc "XOR rC, rA, rB")             (set-r c (logxor (gr a) (gr b))))
(defnios2 xori    (:doc "XORI rB, rA, imm16u")        (set-r b (logxor (gr a) imm16)))
(defnios2 xorhi   (:doc "XORHI rB, rA, imm16u")       (set-r b (logxor (gr a) (ash imm16 16))))
(defnios2 nor     (:doc "NOR rC, rA, rB")             (set-r c (logxor (logior (gr a) (gr b)) #xFFFFFFFF)))

;;; ---- 32-bit R2-only complement-AND & bit manipulation (BMU) ----------------

(defnios2 andci   (:only :r2) (:doc "ANDCI rB, rA, imm16u")
  (set-r b (logandc2 (gr a) imm16)))
(defnios2 andchi  (:only :r2) (:doc "ANDCHI rB, rA, imm16u")
  (set-r b (logandc2 (gr a) (ash imm16 16))))

(defnios2 extract (:only :r2) (:doc "EXTRACT rB, rA, msb, lsb")
  (let* ((w (+ (- msb lsb) 1))
         (mask (if (>= w 32) #xFFFFFFFF (1- (ash 1 w)))))
    (set-r b (if (< msb lsb) 0 (logand (ash (gr a) (- lsb)) mask)))))

(defnios2 insert  (:only :r2) (:doc "INSERT rB, rA, msb, lsb")
  (let* ((w (+ (- msb lsb) 1))
         (mask (if (>= w 32) #xFFFFFFFF (wrap 32 (ash (1- (ash 1 w)) lsb)))))
    (set-r b (if (< msb lsb) 0 (logand (wrap 32 (ash (gr a) lsb)) mask)))))

(defnios2 merge   (:only :r2) (:doc "MERGE rB, rA, msb, lsb")
  (when (>= msb lsb)
    (let* ((w (+ (- msb lsb) 1))
           (mask (if (>= w 32) #xFFFFFFFF (wrap 32 (ash (1- (ash 1 w)) lsb)))))
      (set-r b (logior (logandc2 (gr b) mask) (logand (wrap 32 (ash (gr a) lsb)) mask))))))

;;; ---- 32-bit shifts & rotates -----------------------------------------------

(defnios2 sll     (:doc "SLL rC, rA, rB")             (set-r c (ash (gr a) (logand (gr b) 31))))
(defnios2 slli    (:doc "SLLI rC, rA, imm5")          (set-r c (ash (gr a) imm5)))
(defnios2 srl     (:doc "SRL rC, rA, rB")             (set-r c (ash (gr a) (- (logand (gr b) 31)))))
(defnios2 srli    (:doc "SRLI rC, rA, imm5")          (set-r c (ash (gr a) (- imm5))))
(defnios2 sra     (:doc "SRA rC, rA, rB")             (set-r c (ash (grs a) (- (logand (gr b) 31)))))
(defnios2 srai    (:doc "SRAI rC, rA, imm5")          (set-r c (ash (grs a) (- imm5))))
(defnios2 rol     (:doc "ROL rC, rA, rB")             (set-r c (n2-rol32 (gr a) (logand (gr b) 31))))
(defnios2 roli    (:doc "ROLI rC, rA, imm5")          (set-r c (n2-rol32 (gr a) imm5)))
(defnios2 ror     (:doc "ROR rC, rA, rB")             (set-r c (n2-ror32 (gr a) (logand (gr b) 31))))

;;; ---- 32-bit comparisons ----------------------------------------------------

(defnios2 cmpeq   (:doc "CMPEQ rC, rA, rB")           (set-r c (if (= (gr a) (gr b)) 1 0)))
(defnios2 cmpeqi  (:doc "CMPEQI rB, rA, imm16s")      (set-r b (if (= (grs a) (sext 16 imm16)) 1 0)))
(defnios2 cmpne   (:doc "CMPNE rC, rA, rB")           (set-r c (if (/= (gr a) (gr b)) 1 0)))
(defnios2 cmpnei  (:doc "CMPNEI rB, rA, imm16s")      (set-r b (if (/= (grs a) (sext 16 imm16)) 1 0)))
(defnios2 cmplt   (:doc "CMPLT rC, rA, rB")           (set-r c (if (< (grs a) (grs b)) 1 0)))
(defnios2 cmplti  (:doc "CMPLTI rB, rA, imm16s")      (set-r b (if (< (grs a) (sext 16 imm16)) 1 0)))
(defnios2 cmpltu  (:doc "CMPLTU rC, rA, rB")          (set-r c (if (< (gr a) (gr b)) 1 0)))
(defnios2 cmpltui (:doc "CMPLTUI rB, rA, imm16u")     (set-r b (if (< (gr a) imm16) 1 0)))
(defnios2 cmpge   (:doc "CMPGE rC, rA, rB")           (set-r c (if (>= (grs a) (grs b)) 1 0)))
(defnios2 cmpgei  (:doc "CMPGEI rB, rA, imm16s")      (set-r b (if (>= (grs a) (sext 16 imm16)) 1 0)))
(defnios2 cmpgeu  (:doc "CMPGEU rC, rA, rB")          (set-r c (if (>= (gr a) (gr b)) 1 0)))
(defnios2 cmpgeui (:doc "CMPGEUI rB, rA, imm16u")     (set-r b (if (>= (gr a) imm16) 1 0)))

;;; ---- 32-bit multiply & divide ----------------------------------------------

(defnios2 mul     (:doc "MUL rC, rA, rB")             (set-r c (* (grs a) (grs b))))
(defnios2 muli    (:doc "MULI rB, rA, imm16s")        (set-r b (* (grs a) (sext 16 imm16))))
(defnios2 mulxss  (:doc "MULXSS rC, rA, rB")          (set-r c (ash (* (grs a) (grs b)) -32)))
(defnios2 mulxsu  (:doc "MULXSU rC, rA, rB")          (set-r c (ash (* (grs a) (gr b)) -32)))
(defnios2 mulxuu  (:doc "MULXUU rC, rA, rB")          (set-r c (ash (* (gr a) (gr b)) -32)))

(defnios2 div     (:doc "DIV rC, rA, rB")
  (let ((x (grs a)) (y (grs b)))
    (cond ((= y 0) (raise :divzero))
          ((and (= (gr a) #x80000000) (= y -1)) (set-r c #x80000000))
          (t (set-r c (truncate x y))))))

(defnios2 divu    (:doc "DIVU rC, rA, rB")
  (let ((x (gr a)) (y (gr b)))
    (if (= y 0) (raise :divzero) (set-r c (truncate x y)))))

;;; ---- 16-bit R2 CDX ALU instructions ----------------------------------------

(defnios2 add.n   (:only :r2) (:doc "ADD.N rC3, rA3, rB3")
  (set-r (n2-reg3 c3) (+ (gr (n2-reg3 a3)) (gr (n2-reg3 b3)))))
(defnios2 sub.n   (:only :r2) (:doc "SUB.N rC3, rA3, rB3")
  (set-r (n2-reg3 c3) (- (gr (n2-reg3 a3)) (gr (n2-reg3 b3)))))
(defnios2 addi.n  (:only :r2) (:doc "ADDI.N rB3, rA3, imm3")
  (set-r (n2-reg3 b3) (+ (gr (n2-reg3 a3)) (n2-asi-imm imm3))))
(defnios2 subi.n  (:only :r2) (:doc "SUBI.N rB3, rA3, imm3")
  (set-r (n2-reg3 b3) (- (gr (n2-reg3 a3)) (n2-asi-imm imm3))))
(defnios2 andi.n  (:only :r2) (:doc "ANDI.N rB3, rA3, imm4")
  (set-r (n2-reg3 b3) (logand (gr (n2-reg3 a3)) (n2-andi-imm imm4))))
(defnios2 and.n   (:only :r2) (:doc "AND.N rA3, rA3, rB3")
  (let ((ra (n2-reg3 a3))) (set-r ra (logand (gr ra) (gr (n2-reg3 b3))))))
(defnios2 or.n    (:only :r2) (:doc "OR.N rA3, rA3, rB3")
  (let ((ra (n2-reg3 a3))) (set-r ra (logior (gr ra) (gr (n2-reg3 b3))))))
(defnios2 xor.n   (:only :r2) (:doc "XOR.N rA3, rA3, rB3")
  (let ((ra (n2-reg3 a3))) (set-r ra (logxor (gr ra) (gr (n2-reg3 b3))))))
(defnios2 not.n   (:only :r2) (:doc "NOT.N rA3, rB3")
  (set-r (n2-reg3 a3) (logxor (gr (n2-reg3 b3)) #xFFFFFFFF)))
(defnios2 neg.n   (:only :r2) (:doc "NEG.N rA3, rB3")
  (set-r (n2-reg3 a3) (- (gr (n2-reg3 b3)))))
(defnios2 sll.n   (:only :r2) (:doc "SLL.N rA3, rA3, rB3")
  (let ((ra (n2-reg3 a3))) (set-r ra (ash (gr ra) (logand (gr (n2-reg3 b3)) 31)))))
(defnios2 srl.n   (:only :r2) (:doc "SRL.N rA3, rA3, rB3")
  (let ((ra (n2-reg3 a3))) (set-r ra (ash (gr ra) (- (logand (gr (n2-reg3 b3)) 31))))))
(defnios2 slli.n  (:only :r2) (:doc "SLLI.N rB3, rA3, shamt")
  (set-r (n2-reg3 b3) (ash (gr (n2-reg3 a3)) (n2-shi-imm shamt))))
(defnios2 srli.n  (:only :r2) (:doc "SRLI.N rB3, rA3, shamt")
  (set-r (n2-reg3 b3) (ash (gr (n2-reg3 a3)) (- (n2-shi-imm shamt)))))
(defnios2 mov.n   (:only :r2) (:doc "MOV.N rB, rA")
  (set-r b (gr a)))
(defnios2 movi.n  (:only :r2) (:doc "MOVI.N rA3, imm7")
  (set-r (n2-reg3 a3) (n2-movi-imm imm7)))
