;;;; alu.lisp - MicroBlaze integer ALU, shifts, bitfields, multiply and divide.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [MBREF] chapter 5 (Instruction Set): 52 integer arithmetic, logical,
;;;; comparison, pattern, barrel-shift, bitfield, 1-bit shift, byte-swap,
;;;; multiply and divide instructions. Non-commutative binary ops (rsub*,
;;;; cmp, cmpu, idiv, idivu) place rB on the left and rA on the right.

(in-package :isa.microblaze)

;;; ---- Addition (add/addc/addk/addkc + immediate forms) ---------------------

(defmb add (:asm "add" rd ra rb) (:doc "Add (updates MSR.C)")
  (let* ((a (reg gpr ra)) (b (reg gpr rb))
         (c (carry-out 32 a b 0)))
    (set-reg gpr rd (wrap 32 (+ a b)))
    (mb-set-carry c)))

(defmb addc (:asm "addc" rd ra rb) (:doc "Add with Carry (updates MSR.C)")
  (let* ((a (reg gpr ra)) (b (reg gpr rb)) (cin (reg-field msr c))
         (c (carry-out 32 a b cin)))
    (set-reg gpr rd (wrap 32 (+ a b cin)))
    (mb-set-carry c)))

(defmb addk (:asm "addk" rd ra rb) (:doc "Add and Keep Carry")
  (set-reg gpr rd (wrap 32 (+ (reg gpr ra) (reg gpr rb)))))

(defmb addkc (:asm "addkc" rd ra rb) (:doc "Add with Carry and Keep Carry")
  (set-reg gpr rd (wrap 32 (+ (reg gpr ra) (reg gpr rb) (reg-field msr c)))))

(defmb addi (:asm "addi" rd ra (imm16 imm)) (:doc "Add Immediate (updates MSR.C)")
  (let* ((a (reg gpr ra)) (b (mb-typeb-imm cpu imm))
         (c (carry-out 32 a b 0)))
    (set-reg gpr rd (wrap 32 (+ a b)))
    (mb-set-carry c)))

(defmb addic (:asm "addic" rd ra (imm16 imm)) (:doc "Add Immediate with Carry (updates MSR.C)")
  (let* ((a (reg gpr ra)) (b (mb-typeb-imm cpu imm)) (cin (reg-field msr c))
         (c (carry-out 32 a b cin)))
    (set-reg gpr rd (wrap 32 (+ a b cin)))
    (mb-set-carry c)))

(defmb addik (:asm "addik" rd ra (imm16 imm)) (:doc "Add Immediate and Keep Carry")
  (set-reg gpr rd (wrap 32 (+ (reg gpr ra) (mb-typeb-imm cpu imm)))))

(defmb addikc (:asm "addikc" rd ra (imm16 imm)) (:doc "Add Immediate with Carry and Keep Carry")
  (set-reg gpr rd (wrap 32 (+ (reg gpr ra) (mb-typeb-imm cpu imm) (reg-field msr c)))))

;;; ---- Reverse Subtraction (rB - rA; MSR.C = 1 means no borrow) -------------

(defmb rsub (:asm "rsub" rd ra rb) (:doc "Reverse Subtract rB - rA (updates MSR.C)")
  (let* ((a (reg gpr ra)) (b (reg gpr rb))
         (na (wrap 32 (lognot a)))
         (c (carry-out 32 b na 1)))
    (set-reg gpr rd (wrap 32 (+ b na 1)))
    (mb-set-carry c)))

(defmb rsubc (:asm "rsubc" rd ra rb) (:doc "Reverse Subtract with Carry (updates MSR.C)")
  (let* ((a (reg gpr ra)) (b (reg gpr rb)) (cin (reg-field msr c))
         (na (wrap 32 (lognot a)))
         (c (carry-out 32 b na cin)))
    (set-reg gpr rd (wrap 32 (+ b na cin)))
    (mb-set-carry c)))

(defmb rsubk (:asm "rsubk" rd ra rb) (:doc "Reverse Subtract and Keep Carry")
  (set-reg gpr rd (wrap 32 (- (reg gpr rb) (reg gpr ra)))))

(defmb rsubkc (:asm "rsubkc" rd ra rb) (:doc "Reverse Subtract with Carry and Keep Carry")
  (let ((na (wrap 32 (lognot (reg gpr ra)))))
    (set-reg gpr rd (wrap 32 (+ (reg gpr rb) na (reg-field msr c))))))

(defmb rsubi (:asm "rsubi" rd ra (imm16 imm)) (:doc "Reverse Subtract Immediate (updates MSR.C)")
  (let* ((a (reg gpr ra)) (b (mb-typeb-imm cpu imm))
         (na (wrap 32 (lognot a)))
         (c (carry-out 32 b na 1)))
    (set-reg gpr rd (wrap 32 (+ b na 1)))
    (mb-set-carry c)))

(defmb rsubic (:asm "rsubic" rd ra (imm16 imm)) (:doc "Reverse Subtract Immediate with Carry")
  (let* ((a (reg gpr ra)) (b (mb-typeb-imm cpu imm)) (cin (reg-field msr c))
         (na (wrap 32 (lognot a)))
         (c (carry-out 32 b na cin)))
    (set-reg gpr rd (wrap 32 (+ b na cin)))
    (mb-set-carry c)))

(defmb rsubik (:asm "rsubik" rd ra (imm16 imm)) (:doc "Reverse Subtract Immediate and Keep Carry")
  (set-reg gpr rd (wrap 32 (- (mb-typeb-imm cpu imm) (reg gpr ra)))))

(defmb rsubikc (:asm "rsubikc" rd ra (imm16 imm)) (:doc "Reverse Subtract Immediate with Carry and Keep Carry")
  (let ((na (wrap 32 (lognot (reg gpr ra)))))
    (set-reg gpr rd (wrap 32 (+ (mb-typeb-imm cpu imm) na (reg-field msr c))))))

;;; ---- Signed and Unsigned Compare (rB - rA with true sign in bit 31) -------

(defmb cmp (:asm "cmp" rd ra rb) (:doc "Signed Compare (rB - rA, bit 31 = (rB <s rA))")
  (let* ((a (reg gpr ra)) (b (reg gpr rb))
         (diff (wrap 32 (- b a)))
         (lt (b2i (< (sext 32 b) (sext 32 a)))))
    (set-reg gpr rd (dpb lt (byte 1 31) diff))))

(defmb cmpu (:asm "cmpu" rd ra rb) (:doc "Unsigned Compare (rB - rA, bit 31 = (rB <u rA))")
  (let* ((a (reg gpr ra)) (b (reg gpr rb))
         (diff (wrap 32 (- b a)))
         (lt (b2i (< b a))))
    (set-reg gpr rd (dpb lt (byte 1 31) diff))))

;;; ---- Logical Operations ---------------------------------------------------

(defmb and (:asm "and" rd ra rb) (:doc "Logical AND")
  (set-reg gpr rd (logand (reg gpr ra) (reg gpr rb))))

(defmb andi (:asm "andi" rd ra (imm16 imm)) (:doc "Logical AND Immediate")
  (set-reg gpr rd (logand (reg gpr ra) (mb-typeb-imm cpu imm))))

(defmb andn (:asm "andn" rd ra rb) (:doc "Logical AND with NOT rB")
  (set-reg gpr rd (logandc2 (reg gpr ra) (reg gpr rb))))

(defmb andni (:asm "andni" rd ra (imm16 imm)) (:doc "Logical AND with NOT Immediate")
  (set-reg gpr rd (logandc2 (reg gpr ra) (mb-typeb-imm cpu imm))))

(defmb or (:asm "or" rd ra rb) (:doc "Logical OR")
  (set-reg gpr rd (logior (reg gpr ra) (reg gpr rb))))

(defmb ori (:asm "ori" rd ra (imm16 imm)) (:doc "Logical OR Immediate")
  (set-reg gpr rd (logior (reg gpr ra) (mb-typeb-imm cpu imm))))

(defmb xor (:asm "xor" rd ra rb) (:doc "Logical XOR")
  (set-reg gpr rd (logxor (reg gpr ra) (reg gpr rb))))

(defmb xori (:asm "xori" rd ra (imm16 imm)) (:doc "Logical XOR Immediate")
  (set-reg gpr rd (logxor (reg gpr ra) (mb-typeb-imm cpu imm))))

;;; ---- Pattern Compare and Count Leading Zeros ------------------------------

(defmb clz (:asm "clz" rd ra) (:doc "Count Leading Zeros")
  (set-reg gpr rd (clz 32 (reg gpr ra))))

(defmb pcmpbf (:asm "pcmpbf" rd ra rb) (:doc "Pattern Compare Byte Find (MSB=1..LSB=4, none=0)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (set-reg gpr rd
             (cond ((= (ldb (byte 8 24) a) (ldb (byte 8 24) b)) 1)
                   ((= (ldb (byte 8 16) a) (ldb (byte 8 16) b)) 2)
                   ((= (ldb (byte 8 8) a) (ldb (byte 8 8) b)) 3)
                   ((= (ldb (byte 8 0) a) (ldb (byte 8 0) b)) 4)
                   (t 0)))))

(defmb pcmpeq (:asm "pcmpeq" rd ra rb) (:doc "Pattern Compare Equal")
  (set-reg gpr rd (b2i (= (reg gpr ra) (reg gpr rb)))))

(defmb pcmpne (:asm "pcmpne" rd ra rb) (:doc "Pattern Compare Not Equal")
  (set-reg gpr rd (b2i (/= (reg gpr ra) (reg gpr rb)))))

;;; ---- Barrel Shifts and Bitfield Extract / Insert --------------------------

(defmb bsrl (:asm "bsrl" rd ra rb) (:doc "Barrel Shift Right Logical")
  (set-reg gpr rd (ash (reg gpr ra) (- (logand (reg gpr rb) 31)))))

(defmb bsra (:asm "bsra" rd ra rb) (:doc "Barrel Shift Right Arithmetic")
  (set-reg gpr rd (wrap 32 (ash (sext 32 (reg gpr ra)) (- (logand (reg gpr rb) 31))))))

(defmb bsll (:asm "bsll" rd ra rb) (:doc "Barrel Shift Left Logical")
  (set-reg gpr rd (wrap 32 (ash (reg gpr ra) (logand (reg gpr rb) 31)))))

(defmb bsrli (:asm "bsrli" rd ra imm) (:doc "Barrel Shift Right Logical Immediate")
  (set-reg gpr rd (ash (reg gpr ra) (- imm))))

(defmb bsrai (:asm "bsrai" rd ra imm) (:doc "Barrel Shift Right Arithmetic Immediate")
  (set-reg gpr rd (wrap 32 (ash (sext 32 (reg gpr ra)) (- imm)))))

(defmb bslli (:asm "bslli" rd ra imm) (:doc "Barrel Shift Left Logical Immediate")
  (set-reg gpr rd (wrap 32 (ash (reg gpr ra) imm))))

(defmb bsefi (:asm "bsefi" rd ra immw imms) (:doc "Bitfield Extract Immediate")
  (when (and (> immw 0) (<= (+ immw imms) 32))
    (set-reg gpr rd (logand (ash (reg gpr ra) (- imms)) (1- (ash 1 immw))))))

(defmb bsifi (:asm "bsifi" rd ra immw imms) (:doc "Bitfield Insert Immediate")
  (when (>= immw imms)
    (let* ((width (+ (- immw imms) 1))
           (m (if (= width 32) #xFFFFFFFF (1- (ash 1 width))))
           (shifted (wrap 32 (ash m imms)))
           (ins (wrap 32 (ash (logand (reg gpr ra) m) imms))))
      (set-reg gpr rd (logior (logandc2 (reg gpr rd) shifted) ins)))))

;;; ---- Sign Extend, 1-Bit Shifts, Byte/Halfword Swaps -----------------------

(defmb sext8 (:asm "sext8" rd ra) (:doc "Sign Extend Byte")
  (set-reg gpr rd (wrap 32 (sext 8 (reg gpr ra)))))

(defmb sext16 (:asm "sext16" rd ra) (:doc "Sign Extend Halfword")
  (set-reg gpr rd (wrap 32 (sext 16 (reg gpr ra)))))

(defmb sra (:asm "sra" rd ra) (:doc "Shift Right Arithmetic 1-Bit (bit 0 -> MSR.C)")
  (let ((a (reg gpr ra)))
    (mb-set-carry (bit-at a 0))
    (set-reg gpr rd (wrap 32 (ash (sext 32 a) -1)))))

(defmb src (:asm "src" rd ra) (:doc "Shift Right through Carry 1-Bit")
  (let ((a (reg gpr ra)) (cin (reg-field msr c)))
    (mb-set-carry (bit-at a 0))
    (set-reg gpr rd (logior (ash cin 31) (ash a -1)))))

(defmb srl (:asm "srl" rd ra) (:doc "Shift Right Logical 1-Bit (bit 0 -> MSR.C)")
  (let ((a (reg gpr ra)))
    (mb-set-carry (bit-at a 0))
    (set-reg gpr rd (ash a -1))))

(defmb swapb (:asm "swapb" rd ra) (:doc "Swap Bytes")
  (set-reg gpr rd (bswap 32 (reg gpr ra))))

(defmb swaph (:asm "swaph" rd ra) (:doc "Swap Halfwords")
  (set-reg gpr rd (rotr 32 (reg gpr ra) 16)))

;;; ---- Multiply and Divide --------------------------------------------------

(defmb mul (:asm "mul" rd ra rb) (:doc "Multiply Low 32 Bits")
  (set-reg gpr rd (wrap 32 (* (reg gpr ra) (reg gpr rb)))))

(defmb mulh (:asm "mulh" rd ra rb) (:doc "Multiply High Signed")
  (set-reg gpr rd (ldb (byte 32 32) (* (sext 32 (reg gpr ra)) (sext 32 (reg gpr rb))))))

(defmb mulhu (:asm "mulhu" rd ra rb) (:doc "Multiply High Unsigned")
  (set-reg gpr rd (ldb (byte 32 32) (* (reg gpr ra) (reg gpr rb)))))

(defmb mulhsu (:asm "mulhsu" rd ra rb) (:doc "Multiply High Signed rA x Unsigned rB")
  (set-reg gpr rd (ldb (byte 32 32) (* (sext 32 (reg gpr ra)) (reg gpr rb)))))

(defmb muli (:asm "muli" rd ra (imm16 imm)) (:doc "Multiply Immediate Low 32 Bits")
  (set-reg gpr rd (wrap 32 (* (reg gpr ra) (mb-typeb-imm cpu imm)))))

(defmb idiv (:asm "idiv" rd ra rb) (:doc "Signed Integer Divide (rB / rA)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (cond
      ((= a 0)
       (set-reg-field msr dz 1)
       (set-reg gpr rd 0)
       (when (/= (reg-field msr ee) 0) (raise :divzero)))
      ((and (= b #x80000000) (= a #xFFFFFFFF))
       (set-reg-field msr dz 1)
       (set-reg gpr rd #x80000000)
       (when (/= (reg-field msr ee) 0) (raise :divzero)))
      (t
       (set-reg gpr rd (wrap 32 (truncate (sext 32 b) (sext 32 a))))))))

(defmb idivu (:asm "idivu" rd ra rb) (:doc "Unsigned Integer Divide (rB / rA)")
  (let ((a (reg gpr ra)) (b (reg gpr rb)))
    (if (= a 0)
        (progn
          (set-reg-field msr dz 1)
          (set-reg gpr rd 0)
          (when (/= (reg-field msr ee) 0) (raise :divzero)))
        (set-reg gpr rd (truncate b a)))))
