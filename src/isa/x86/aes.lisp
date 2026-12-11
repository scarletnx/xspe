;;;; aes.lisp - the AES transformations the AES-NI pages name (ShiftRows, SubBytes, MixColumns, their inverses, SubWord, RotWord).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Operation sections of AESENC, AESENCLAST, AESDEC, AESDECLAST,
;;;; AESIMC and AESKEYGENASSIST ([SDM] Vol. 2A) call the transformations of
;;;; [FIPS197] by their names and do not define them: sdmgen reads each call
;;;; as the macro of the same name below, each the transformation of
;;;; src/core/aes.lisp. The state is the 128-bit operand, byte i its bits 8i
;;;; to 8i + 7: row i mod 4 of column i / 4 ([FIPS197] 3.4, the input bytes
;;;; in order; as src/isa/a64/crypto.lisp reads AESE). A word of
;;;; AESKEYGENASSIST (X1, X3) is 32 bits, byte 0 its low 8: RotWord([a0 a1
;;;; a2 a3]) = [a1 a2 a3 a0] ([FIPS197] 5.2) is a rotation right by 8 bits.

(in-package :isa.x86)

(defmacro x86-aes-shift-rows (state) "ShiftRows ([FIPS197] 5.1.2)" `(aes-shift-rows ,state))
(defmacro x86-aes-inv-shift-rows (state) "InvShiftRows ([FIPS197] 5.3.1)" `(aes-inv-shift-rows ,state))
(defmacro x86-aes-sub-bytes (state) "SubBytes ([FIPS197] 5.1.1)" `(aes-sub-bytes ,state))
(defmacro x86-aes-inv-sub-bytes (state) "InvSubBytes ([FIPS197] 5.3.2)" `(aes-inv-sub-bytes ,state))
(defmacro x86-aes-mix-columns (state) "MixColumns ([FIPS197] 5.1.3)" `(aes-mix-columns ,state))
(defmacro x86-aes-inv-mix-columns (state) "InvMixColumns ([FIPS197] 5.3.3)" `(aes-inv-mix-columns ,state))
(defmacro x86-aes-sub-word (word) "SubWord ([FIPS197] 5.2)" `(aes-sub-word ,word))
(defmacro x86-aes-rot-word (word) "RotWord ([FIPS197] 5.2)" `(aes-rot-word ,word))

(defmacro x86-gf2p8-mul (a b)
  "GF(2^8) product modulo x^8 + x^4 + x^3 + x + 1 (#x11B, GF2P8MULB)"
  (let ((va (gensym "A")) (vb (gensym "B")) (p (gensym "P")) (k (gensym "K")))
    `(let ((,va (wrap 8 ,a)) (,vb (wrap 8 ,b)) (,p 0))
       (declare (type (unsigned-byte 16) ,va ,vb ,p))
       (dotimes (,k 8)
         (when (/= (logand ,vb 1) 0) (setq ,p (logxor ,p ,va)))
         (setq ,va (logand (logxor (ash ,va 1) (if (/= (logand ,va #x80) 0) #x11B 0)) #xFF)
               ,vb (ash ,vb -1)))
       (wrap 8 ,p))))
