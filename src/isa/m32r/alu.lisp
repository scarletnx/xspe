;;;; alu.lisp - M32R/M32RX/M32R2 arithmetic, logic, shift, compare, divide and saturate semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Semantics follow [M32R2MAN] and GNU binutils' cpu/m32r.cpu [BINUTILS].

(in-package :isa.m32r)

;;; ---- register/immediate moves and constants -------------------------------

(defm32r mv (:asm "mv" r1 r2) (:doc "Move register")
  (set-reg gpr r1 (reg gpr r2)))

(defm32r ldi8 (:asm "ldi8" r1 (simm8 simm8)) (:doc "Load 8-bit signed immediate")
  (set-reg gpr r1 (wrap 32 (sext 8 simm8))))

(defm32r ldi16 (:asm "ldi16" r1 (simm16 simm16)) (:doc "Load 16-bit signed immediate")
  (set-reg gpr r1 (wrap 32 (sext 16 simm16))))

(defm32r ld24 (:asm "ld24" r1 (uimm24 uimm24)) (:doc "Load 24-bit unsigned immediate")
  (set-reg gpr r1 uimm24))

(defm32r seth (:asm "seth" r1 hi16) (:doc "Set high 16 bits")
  (set-reg gpr r1 (wrap 32 (ash hi16 16))))

;;; ---- addition and subtraction ---------------------------------------------

(defm32r add (:asm "add" r1 r2) (:doc "Add")
  (set-reg gpr r1 (wrap 32 (+ (reg gpr r1) (reg gpr r2)))))

(defm32r add3 (:asm "add3" r1 r2 (simm16 simm16)) (:doc "Add 3-operand signed 16-bit immediate")
  (set-reg gpr r1 (wrap 32 (+ (reg gpr r2) (sext 16 simm16)))))

(defm32r addi (:asm "addi" r1 (simm8 simm8)) (:doc "Add 8-bit signed immediate")
  (set-reg gpr r1 (wrap 32 (+ (reg gpr r1) (sext 8 simm8)))))

(defm32r addv (:asm "addv" r1 r2) (:doc "Add with signed overflow into C")
  (let ((a (reg gpr r1)) (b (reg gpr r2)))
    (set-reg gpr r1 (wrap 32 (+ a b)))
    (m32r-set-cond cpu (add-overflow 32 a b))))

(defm32r addv3 (:asm "addv3" r1 r2 (simm16 simm16)) (:doc "Add immediate with signed overflow into C")
  (let ((a (reg gpr r2)) (b (wrap 32 (sext 16 simm16))))
    (set-reg gpr r1 (wrap 32 (+ a b)))
    (m32r-set-cond cpu (add-overflow 32 a b))))

(defm32r addx (:asm "addx" r1 r2) (:doc "Add extended with carry in/out C")
  (let ((a (reg gpr r1)) (b (reg gpr r2)) (c (m32r-cond cpu)))
    (set-reg gpr r1 (wrap 32 (+ a b c)))
    (m32r-set-cond cpu (carry-out 32 a b c))))

(defm32r sub (:asm "sub" r1 r2) (:doc "Subtract")
  (set-reg gpr r1 (wrap 32 (- (reg gpr r1) (reg gpr r2)))))

(defm32r subv (:asm "subv" r1 r2) (:doc "Subtract with signed overflow into C")
  (let ((a (reg gpr r1)) (b (reg gpr r2)))
    (set-reg gpr r1 (wrap 32 (- a b)))
    (m32r-set-cond cpu (sub-overflow 32 a b))))

(defm32r subx (:asm "subx" r1 r2) (:doc "Subtract extended with borrow in/out C")
  (let ((a (reg gpr r1)) (b (reg gpr r2)) (c (m32r-cond cpu)))
    (set-reg gpr r1 (wrap 32 (- a b c)))
    (m32r-set-cond cpu (borrow-out 32 a b c))))

(defm32r neg (:asm "neg" r1 r2) (:doc "Negate")
  (set-reg gpr r1 (wrap 32 (- (reg gpr r2)))))

;;; ---- bitwise logical operations -------------------------------------------

(defm32r and (:asm "and" r1 r2) (:doc "Bitwise AND")
  (set-reg gpr r1 (logand (reg gpr r1) (reg gpr r2))))

(defm32r and3 (:asm "and3" r1 r2 uimm16) (:doc "Bitwise AND with 16-bit unsigned immediate")
  (set-reg gpr r1 (logand (reg gpr r2) uimm16)))

(defm32r or (:asm "or" r1 r2) (:doc "Bitwise OR")
  (set-reg gpr r1 (logior (reg gpr r1) (reg gpr r2))))

(defm32r or3 (:asm "or3" r1 r2 uimm16) (:doc "Bitwise OR with 16-bit unsigned immediate")
  (set-reg gpr r1 (logior (reg gpr r2) uimm16)))

(defm32r xor (:asm "xor" r1 r2) (:doc "Bitwise XOR")
  (set-reg gpr r1 (logxor (reg gpr r1) (reg gpr r2))))

(defm32r xor3 (:asm "xor3" r1 r2 uimm16) (:doc "Bitwise XOR with 16-bit unsigned immediate")
  (set-reg gpr r1 (logxor (reg gpr r2) uimm16)))

(defm32r not (:asm "not" r1 r2) (:doc "Bitwise NOT")
  (set-reg gpr r1 (wrap 32 (lognot (reg gpr r2)))))

;;; ---- shifts ---------------------------------------------------------------

(defm32r sll (:asm "sll" r1 r2) (:doc "Shift left logical by register")
  (set-reg gpr r1 (wrap 32 (ash (reg gpr r1) (logand (reg gpr r2) 31)))))

(defm32r sll3 (:asm "sll3" r1 r2 (simm16 simm16)) (:doc "Shift left logical 3-operand")
  (set-reg gpr r1 (wrap 32 (ash (reg gpr r2) (logand simm16 31)))))

(defm32r slli (:asm "slli" r1 uimm5) (:doc "Shift left logical immediate")
  (set-reg gpr r1 (wrap 32 (ash (reg gpr r1) uimm5))))

(defm32r sra (:asm "sra" r1 r2) (:doc "Shift right arithmetic by register")
  (set-reg gpr r1 (wrap 32 (ash (sext 32 (reg gpr r1)) (- (logand (reg gpr r2) 31))))))

(defm32r sra3 (:asm "sra3" r1 r2 (simm16 simm16)) (:doc "Shift right arithmetic 3-operand")
  (set-reg gpr r1 (wrap 32 (ash (sext 32 (reg gpr r2)) (- (logand simm16 31))))))

(defm32r srai (:asm "srai" r1 uimm5) (:doc "Shift right arithmetic immediate")
  (set-reg gpr r1 (wrap 32 (ash (sext 32 (reg gpr r1)) (- uimm5)))))

(defm32r srl (:asm "srl" r1 r2) (:doc "Shift right logical by register")
  (set-reg gpr r1 (ash (reg gpr r1) (- (logand (reg gpr r2) 31)))))

(defm32r srl3 (:asm "srl3" r1 r2 (simm16 simm16)) (:doc "Shift right logical 3-operand")
  (set-reg gpr r1 (ash (reg gpr r2) (- (logand simm16 31)))))

(defm32r srli (:asm "srli" r1 uimm5) (:doc "Shift right logical immediate")
  (set-reg gpr r1 (ash (reg gpr r1) (- uimm5))))

;;; ---- comparisons and byte zero check --------------------------------------

(defm32r cmp (:asm "cmp" r1 r2) (:doc "Compare signed less-than into C")
  (m32r-set-cond cpu (b2i (< (sext 32 (reg gpr r1)) (sext 32 (reg gpr r2))))))

(defm32r cmpi (:asm "cmpi" r2 (simm16 simm16)) (:doc "Compare signed less-than immediate into C")
  (m32r-set-cond cpu (b2i (< (sext 32 (reg gpr r2)) (sext 16 simm16)))))

(defm32r cmpu (:asm "cmpu" r1 r2) (:doc "Compare unsigned less-than into C")
  (m32r-set-cond cpu (b2i (< (reg gpr r1) (reg gpr r2)))))

(defm32r cmpui (:asm "cmpui" r2 (simm16 simm16)) (:doc "Compare unsigned less-than sign-extended immediate into C")
  (m32r-set-cond cpu (b2i (< (reg gpr r2) (wrap 32 (sext 16 simm16))))))

(defm32r cmpeq (:asm "cmpeq" r1 r2) (:doc "Compare equal into C (M32RX)")
  (m32r-set-cond cpu (b2i (= (reg gpr r1) (reg gpr r2)))))

(defm32r cmpz (:asm "cmpz" r2) (:doc "Compare equal to zero into C (M32RX)")
  (m32r-set-cond cpu (b2i (= (reg gpr r2) 0))))

(defm32r pcmpbz (:asm "pcmpbz" r2) (:doc "Parallel compare bytes with zero into C (M32RX)")
  (let ((v (reg gpr r2)))
    (m32r-set-cond cpu
      (b2i (or (= (bit-field v 0 8) 0)
               (= (bit-field v 8 8) 0)
               (= (bit-field v 16 8) 0)
               (= (bit-field v 24 8) 0))))))

;;; ---- multiply, divide and remainder ---------------------------------------

(defm32r mul (:asm "mul" r1 r2) (:doc "Multiply 32x32 -> low 32 bits")
  (set-reg gpr r1 (wrap 32 (* (sext 32 (reg gpr r1)) (sext 32 (reg gpr r2))))))

(defm32r div (:asm "div" r1 r2) (:doc "Signed 32-bit divide")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (m32r-sdiv (sext 32 (reg gpr r1)) (sext 32 b))))))

(defm32r divu (:asm "divu" r1 r2) (:doc "Unsigned 32-bit divide")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (truncate (reg gpr r1) b)))))

(defm32r rem (:asm "rem" r1 r2) (:doc "Signed 32-bit remainder")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (m32r-srem (sext 32 (reg gpr r1)) (sext 32 b))))))

(defm32r remu (:asm "remu" r1 r2) (:doc "Unsigned 32-bit remainder")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (rem (reg gpr r1) b)))))

(defm32r divh (:asm "divh" r1 r2) (:doc "Signed 16-bit dividend divide (M32RX)")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (m32r-sdiv (sext 16 (reg gpr r1)) (sext 32 b))))))

(defm32r divuh (:asm "divuh" r1 r2) (:doc "Unsigned 16-bit quotient divide (M32R2)")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (truncate (reg gpr r1) b)))))

(defm32r divb (:asm "divb" r1 r2) (:doc "Signed 8-bit dividend divide (M32R2)")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (m32r-sdiv (sext 8 (reg gpr r1)) (sext 32 b))))))

(defm32r divub (:asm "divub" r1 r2) (:doc "Unsigned 8-bit quotient divide (M32R2)")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (truncate (reg gpr r1) b)))))

(defm32r remh (:asm "remh" r1 r2) (:doc "Signed 16-bit dividend remainder (M32R2)")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (m32r-srem (sext 16 (reg gpr r1)) (sext 32 b))))))

(defm32r remuh (:asm "remuh" r1 r2) (:doc "Unsigned 16-bit quotient remainder (M32R2)")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (rem (reg gpr r1) b)))))

(defm32r remb (:asm "remb" r1 r2) (:doc "Signed 8-bit dividend remainder (M32R2)")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (m32r-srem (sext 8 (reg gpr r1)) (sext 32 b))))))

(defm32r remub (:asm "remub" r1 r2) (:doc "Unsigned 8-bit quotient remainder (M32R2)")
  (let ((b (reg gpr r2)))
    (when (/= b 0)
      (set-reg gpr r1 (rem (reg gpr r1) b)))))

;;; ---- saturation (M32RX / M32R2) -------------------------------------------

(defm32r satb (:asm "satb" r1 r2) (:doc "Saturate signed 32-bit value to signed byte [-128, 127]")
  (set-reg gpr r1 (wrap 32 (sats 8 (sext 32 (reg gpr r2))))))

(defm32r sath (:asm "sath" r1 r2) (:doc "Saturate signed 32-bit value to signed halfword [-32768, 32767]")
  (set-reg gpr r1 (wrap 32 (sats 16 (sext 32 (reg gpr r2))))))

(defm32r sat (:asm "sat" r1 r2) (:doc "Saturate 32-bit value on C overflow flag")
  (let ((v (reg gpr r2)))
    (set-reg gpr r1
      (if (/= (m32r-cond cpu) 0)
          (if (< (sext 32 v) 0) #x7FFFFFFF #x80000000)
          v))))
