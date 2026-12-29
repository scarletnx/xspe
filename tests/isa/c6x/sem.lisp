;;;; sem.lisp - concrete semantic tests for TI TMS320C6000 (C62x, C64x, C64x+, C67x, C674x).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One instruction at a time (SPACED); pipe.lisp tests packets and delay slots.

(in-package :isa.c6x)

;;; ====================================================================
;;; 1. C62x: Dual A/B files, cross-path, predication, ALU, shift, bit, MPY
;;; ====================================================================

(let ((cpu (run-c6x :c62x
            (spaced :c62x (list (c6x-encode :c62x 'mvk.s :s 0 :dst 1 :cst 100)              ; A1 = 100
                  (c6x-encode :c62x 'mvk.s :s 1 :dst 1 :cst 25)               ; B1 = 25
                  ;; Cross-path add: A2 = A1 + B1 (s=0, x=1 -> src1=A1, src2=B1)
                  (c6x-encode :c62x 'add.l_si_xsi_si :s 0 :x 1 :dst 2 :src1 1 :src2 1) ; A2 = 125
                  ;; Predicated [A1]: executes because A1 != 0 (creg=4, z=0) -> A3 = 125 + 7 = 132
                  (c6x-encode :c62x 'add.l_s5_xsi_si :creg 4 :z 0 :s 0 :x 0 :dst 3 :src1 7 :src2 2)
                  ;; Predicated [!A1]: skipped because A1 != 0 (creg=4, z=1) -> A3 stays 132
                  (c6x-encode :c62x 'mvk.s :creg 4 :z 1 :s 0 :dst 3 :cst 999)
                  ;; MPY 16x16: A4 = A1 * B1 = 2500
                  (c6x-encode :c62x 'mpy.m_sl16_xsl16_si :s 0 :x 1 :dst 4 :src1 1 :src2 1)
                  ;; MVK + MVKH 32-bit constant: A5 = #x12345678
                  (c6x-encode :c62x 'mvk.s  :s 0 :dst 5 :cst #x5678)
                  (c6x-encode :c62x 'mvkh.s :s 0 :dst 5 :cst #x1234)
                  ;; EXTU bits 15..8 of A5 (csta=16, cstb=24) -> #x56
                  (c6x-encode :c62x 'extu.s :s 0 :dst 6 :src2 5 :csta 16 :cstb 24)
                  ;; LMBD(1, #x00100000) -> 11
                  (c6x-encode :c62x 'mvk.s  :s 0 :dst 7 :cst 0)
                  (c6x-encode :c62x 'mvkh.s :s 0 :dst 7 :cst #x0010)
                  (c6x-encode :c62x 'lmbd.l_s5_xui_ui :s 0 :x 0 :dst 8 :src1 1 :src2 7)
                  ;; Compare: cmplt(B1=25, A1=100) -> B0 = 1
                  (c6x-encode :c62x 'cmplt.l_si_xsi_ui :s 1 :x 1 :dst 0 :src1 1 :src2 1)
                  ;; Saturating add: 0x7FFFFFF0 + 0x100 -> 0x7FFFFFFF & CSR.SAT=1
                  (c6x-encode :c62x 'sadd.l_si_xsi_si :s 0 :x 0 :dst 9 :src1 10 :src2 11)
                  (c6x-encode :c62x 'idle.nfu)))
            :aregs '((10 #x7FFFFFF0) (11 #x100)))))
  (chk "c62x-cross-add" (aref (c6x-a cpu) 2) 125)
  (chk "c62x-pred"      (aref (c6x-a cpu) 3) 132)
  (chk "c62x-mpy"       (aref (c6x-a cpu) 4) 2500)
  (chk "c62x-mvkh"      (aref (c6x-a cpu) 5) #x12345678)
  (chk "c62x-extu"      (aref (c6x-a cpu) 6) #x56)
  (chk "c62x-lmbd"      (aref (c6x-a cpu) 8) 11)
  (chk "c62x-cmplt"     (aref (c6x-b cpu) 0) 1)
  (chk "c62x-sadd"      (aref (c6x-a cpu) 9) #x7FFFFFFF)
  (chk "c62x-csr-sat"   (ldb (byte 1 9) (aref (c6x-cr cpu) +cr-csr+)) 1))

;; C62x .D load/store addressing modes (post-increment, pre-decrement, B15 long) + MVC
(let ((cpu (run-c6x :c62x
            (spaced :c62x (list ;; STW A1, *A4++[1] (mode=11, y=0, s=0, baser=4, offsetr=1, srcdst=1)
                  (c6x-encode :c62x 'stw.d :s 0 :y 0 :mode 11 :baser 4 :offsetr 1 :srcdst 1)
                  ;; STW A2, *A4++[1]
                  (c6x-encode :c62x 'stw.d :s 0 :y 0 :mode 11 :baser 4 :offsetr 1 :srcdst 2)
                  ;; LDW *--A4[1], B2 (mode=8, y=0, s=1, baser=4, offsetr=1, srcdst=2)
                  (c6x-encode :c62x 'ldw.d :s 1 :y 0 :mode 8  :baser 4 :offsetr 1 :srcdst 2)
                  ;; LDW *--A4[1], B3
                  (c6x-encode :c62x 'ldw.d :s 1 :y 0 :mode 8  :baser 4 :offsetr 1 :srcdst 3)
                  ;; STW B2, *+B15[2] (long form: y=1, s=1, dst=2, offsetr=2)
                  (c6x-encode :c62x 'stw.d.2 :s 1 :y 1 :dst 2 :offsetr 2)
                  ;; LDW *+B15[2], A6 (y=1, s=0, dst=6, offsetr=2)
                  (c6x-encode :c62x 'ldw.d.2 :s 0 :y 1 :dst 6 :offsetr 2)
                  ;; MVC B2 -> AMR (cr0), then AMR -> B5: the six high bits of AMR are reserved
                  (c6x-encode :c62x 'mvc.to_cr   :x 0 :dst +cr-amr+ :src2 2)
                  (c6x-encode :c62x 'mvc.from_cr :dst 5 :src2 +cr-amr+)
                  (c6x-encode :c62x 'idle.nfu)))
            :aregs '((1 #x11223344) (2 #x55667788) (4 #x400)))))
  (chk "c62x-ldw-b2"  (aref (c6x-b cpu) 2) #x55667788)
  (chk "c62x-ldw-b3"  (aref (c6x-b cpu) 3) #x11223344)
  (chk "c62x-base-a4" (aref (c6x-a cpu) 4) #x400)
  (chk "c62x-b15-ldw" (aref (c6x-a cpu) 6) #x55667788)
  (chk "c62x-mvc"     (aref (c6x-b cpu) 5) #x01667788))

;;; ====================================================================
;;; 2. C64x / C64x+: Packed SIMD, DOTP2, DOTPU4, PACK, BITC4, MPY32, CALLP
;;; ====================================================================

(let ((cpu (run-c6x :c64xp
            (spaced :c64xp (list ;; ADD2: (10, -5) + (20, 15) = (30, 10)
                  (c6x-encode :c64xp 'add2.l :s 0 :x 0 :dst 3 :src1 1 :src2 2)
                  ;; DOTP2: 10*20 + (-5)*15 = 200 - 75 = 125
                  (c6x-encode :c64xp 'dotp2.m_s2_xs2_si :s 0 :x 0 :dst 4 :src1 1 :src2 2)
                  ;; DOTPU4: 1*5 + 2*6 + 3*7 + 4*8 = 5+12+21+32 = 70
                  (c6x-encode :c64xp 'dotpu4.m :s 0 :x 0 :dst 7 :src1 5 :src2 6)
                  ;; SUBABS4: |1-5|,|2-6|,|3-7|,|4-8| = 0x04040404
                  (c6x-encode :c64xp 'subabs4.l :s 0 :x 0 :dst 8 :src1 5 :src2 6)
                  ;; BITC4(#xFF0F0301) = #x08040201
                  (c6x-encode :c64xp 'bitc4.m :s 0 :x 0 :dst 9 :src2 10)
                  ;; MPY32 64-bit: #x10000 * #x10000 -> A13:A12 = #x00000001_00000000
                  (c6x-encode :c64xp 'mpy32.32_32_64 :s 0 :x 0 :dst 12 :src1 11 :src2 11)
                  ;; ADDSUB: A15:A14 = (100+25, 100-25) = (125, 75)
                  (c6x-encode :c64xp 'addsub.l :s 0 :x 0 :dst 14 :src1 16 :src2 17)
                  ;; CALLP to #x180 (PFC=#x120, offset = (#x180-#x120)/4 = 24)
                  (c6x-encode :c64xp 'callp.s :s 1 :cst 24)
                  (c6x-encode :c64xp 'idle.nfu)))
            :aregs '((1 #x000AFFFB) (2 #x0014000F)
                     (5 #x04030201) (6 #x08070605)
                     (10 #xFF0F0301) (11 #x00010000)
                     (16 100) (17 25))
            :mem (list (list #x180 (c6x-encode :c64xp 'add.l_s5_xsi_si :s 0 :x 0 :dst 18 :src1 15 :src2 18))
                       (list #x184 (c6x-encode :c64xp 'b.s.2 :x 0 :src2 3))
                       (list #x188 (c6x-encode :c64xp 'nop.nfu :op 4)))))) ; B B3 (return)
  (chk "c64xp-add2"    (aref (c6x-a cpu) 3) #x001E000A)
  (chk "c64xp-dotp2"   (aref (c6x-a cpu) 4) 125)
  (chk "c64xp-dotpu4"  (aref (c6x-a cpu) 7) 70)
  (chk "c64xp-subabs4" (aref (c6x-a cpu) 8) #x04040404)
  (chk "c64xp-bitc4"   (aref (c6x-a cpu) 9) #x08040201)
  (chk "c64xp-mpy32lo" (aref (c6x-a cpu) 12) 0)
  (chk "c64xp-mpy32hi" (aref (c6x-a cpu) 13) 1)
  (chk "c64xp-addsub-lo" (aref (c6x-a cpu) 14) 75)
  (chk "c64xp-addsub-hi" (aref (c6x-a cpu) 15) 125)
  (chk "c64xp-callp-ret" (aref (c6x-a cpu) 18) 15))

;;; ====================================================================
;;; 3. C67x / C674x: IEEE 754 single & double floating point
;;; ====================================================================

(let ((cpu (run-c6x :c674x
            (spaced :c674x (list ;; ADDSP: A2 = 1.5f + 2.5f = 4.0f (#x40800000)
                  (c6x-encode :c674x 'addsp.l :s 0 :x 0 :dst 2 :src1 0 :src2 1)
                  ;; MPYSP: A3 = 4.0f * 2.5f = 10.0f (#x41200000)
                  (c6x-encode :c674x 'mpysp.m :s 0 :x 0 :dst 3 :src1 2 :src2 1)
                  ;; SPDP: A5:A4 = (double)10.0f = 10.0d (#x40240000_00000000)
                  (c6x-encode :c674x 'spdp.s  :s 0 :x 0 :dst 4 :src2 3)
                  ;; ADDDP: A9:A8 = 10.0d + 2.5d = 12.5d (#x40290000_00000000)
                  (c6x-encode :c674x 'adddp.l :s 0 :x 0 :dst 8 :src1 4 :src2 6)
                  ;; DPTRUNC: A10 = (int)12.5d = 12
                  (c6x-encode :c674x 'dptrunc.l :s 0 :dst 10 :src2 9 :src1 8)
                  ;; CMPLTSP: 1.5f < 2.5f -> A11 = 1
                  (c6x-encode :c674x 'cmpltsp.s :s 0 :x 0 :dst 11 :src1 0 :src2 1)
                  ;; INTSP: A12 = (float)12 = 12.0f (#x41400000)
                  (c6x-encode :c674x 'intsp.l :s 0 :x 0 :dst 12 :src2 10)
                  (c6x-encode :c674x 'idle.nfu)))
            :aregs '((0 #x3FC00000) ; 1.5f
                     (1 #x40200000) ; 2.5f
                     (6 #x00000000) (7 #x40040000))))) ; 2.5d
  (chk "c674x-addsp"   (aref (c6x-a cpu) 2) #x40800000)
  (chk "c674x-mpysp"   (aref (c6x-a cpu) 3) #x41200000)
  (chk "c674x-spdp-hi" (aref (c6x-a cpu) 5) #x40240000)
  (chk "c674x-adddp-hi" (aref (c6x-a cpu) 9) #x40290000)
  (chk "c674x-dptrunc" (aref (c6x-a cpu) 10) 12)
  (chk "c674x-cmpltsp" (aref (c6x-a cpu) 11) 1)
  (chk "c674x-intsp"   (aref (c6x-a cpu) 12) #x41400000))

(summary "c6x_sem")
