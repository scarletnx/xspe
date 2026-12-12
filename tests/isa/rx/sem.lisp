;;;; sem.lisp - concrete Renesas RX semantics tests across rxv1, rxv2, and rxv3.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(defun test-common (m)
  ;; 1. MOV immediates + arithmetic (ADD, ADC, SUB, SBB, MUL, EMUL, DIV, DIVU)
  (let ((c (setup m (rx-assemble m '((mov_ir.0 10 1)                ; r1 = 10
                                     (mov_ir.1 2 25)                ; r2 = 25
                                     (add_rrr 3 1 2)                ; r3 = 35
                                     (sub_rrr 4 1 2)                ; r4 = r2 - r1 = 15
                                     (mul_rrr 5 1 2)                ; r5 = 250
                                     (:mov.l.i 6 #x12345678)
                                     (revl 6 7)                     ; r7 = #x78563412
                                     (revw 6 8)                     ; r8 = #x34127856
                                     (divu_ir 1 5 :trail 10)        ; r5 = 250 / 10 = 25 (li=1 -> 1B)
                                     (neg_rr.1 4 9)                 ; r9 = -15
                                     (abs_rr.1 9 10)                ; r10 = 15
                                     (wait))
                                 #x1000))))
    (steps m c 30)
    (want m "add_rrr r3=35" (rr c 3) 35)
    (want m "sub_rrr r4=15" (rr c 4) 15)
    (want m "divu r5=25" (rr c 5) 25)
    (want m "revl r7=#x78563412" (rr c 7) #x78563412)
    (want m "revw r8=#x34127856" (rr c 8) #x34127856)
    (want m "abs(-15) r10=15" (rr c 10) 15))

  ;; 2. Bit ops + shifts/rotates
  (let ((c (setup m (rx-assemble m '((mov_ir.0 0 1)
                                     (bset_ir 5 1)                  ; r1 = 32
                                     (bset_ir 2 1)                  ; r1 = 36
                                     (bclr_ir 5 1)                  ; r1 = 4
                                     (bnot_ir 0 1)                  ; r1 = 5
                                     (btst_ir 2 1)                  ; bit 2 = 1 -> C=1, Z=0
                                     (sccnd 2 3 2 2)                ; r2 = (C==1) -> 1
                                     (shll_irr.0 3 1)               ; r1 = 5 << 3 = 40
                                     (shlr_irr.0 1 1)               ; r1 = 20
                                     (rotl_ir 4 1)                  ; r1 = 320
                                     (wait))
                                 #x1000))))
    (steps m c 20)
    (want m "bit+shift+rot r1=320" (rr c 1) 320)
    (want m "btst+sccnd r2=1" (rr c 2) 1))

  ;; 3. Memory, stack (PUSH/POP/PUSHM/POPM), XCHG, and SMOVF
  (mem-write 32 #x2000 #xCAFEBABE :le)
  (mem-write 32 #x2010 0 :le)
  (let ((c (setup m (rx-assemble m '((:mov.l.i 1 #x2010)            ; dst
                                     (:mov.l.i 2 #x2000)            ; src
                                     (mov_ir.0 4 3)                 ; len = 4
                                     (smovf)                        ; copy 4 bytes
                                     (:mov.l.i 4 #x11223344)
                                     (:mov.l.i 5 #x55667788)
                                     (xchg_rr 4 5)
                                     (pushm 4 5)                    ; push r5, r4
                                     (mov_ir.0 0 4)
                                     (mov_ir.0 0 5)
                                     (popm 4 5)                     ; pop r4, r5
                                     (wait))
                                 #x1000))))
    (steps m c 20)
    (want m "smovf copied #xCAFEBABE" (mem-read 32 #x2010 :le) #xCAFEBABE)
    (want m "xchg+pushm/popm r4=#x55667788" (rr c 4) #x55667788)
    (want m "xchg+pushm/popm r5=#x11223344" (rr c 5) #x11223344))

  ;; 4. Branches, BSR/RTS, DSP MACLO/MVFACMI
  (let ((c (setup m (rx-assemble m '((mov_ir.0 7 1)
                                     (mov_ir.0 6 2)
                                     (:bsr.w sub)
                                     ;; DSP: mullo 7*6=42 (<<16 in ACC), maclo 3*4=12 -> 54 (<<16)
                                     (mullo 1 2)
                                     (mov_ir.0 3 4)
                                     (mov_ir.0 4 5)
                                     (maclo 4 5)
                                     (mvfacmi 6)                    ; r6 = ACC[47:16] = 54
                                     (wait)
                                     sub
                                     (add_rrr 3 1 2)                ; r3 = 13
                                     (rts))
                                 #x1000))))
    (steps m c 20)
    (want m "bsr/rts r3=13" (rr c 3) 13)
    (want m "mullo+maclo+mvfacmi r6=54" (rr c 6) 54))

  ;; 5. Single-precision IEEE 754 FPU (ITOF, FADD, FMUL, FCMP, FTOI)
  (let ((c (setup m (rx-assemble m '((mov_ir.0 10 1)                ; r1 = 10
                                     (itof.0 3 1 2)                 ; r2 = 10.0f (#x41200000)
                                     (fadd_ir 2 :trail #x00 #x00 #xA0 #x40) ; + 5.0f = 15.0f (#x41700000)
                                     (fmul_ir 2 :trail #x00 #x00 #xC0 #x3F) ; * 1.5f = 22.5f (#x41B40000)
                                     (ftoi 3 2 3)                   ; r3 = trunc(22.5) = 22
                                     (fcmp_ir 2 :trail #x00 #x00 #xB4 #x41) ; == 22.5f -> Z=1
                                     (sccnd 2 3 4 0)                ; r4 = (Z==1) -> 1
                                     (wait))
                                 #x1000))))
    (steps m c 20)
    (want m "fpu 15.0*1.5=22.5f" (rr c 2) #x41B40000)
    (want m "ftoi(22.5)=22" (rr c 3) 22)
    (want m "fcmp eq r4=1" (rr c 4) 1))

  ;; 6. System: SETPSW/CLRPSW, MVTIPL, INT
  (let ((c (setup m (rx-assemble m '((mvtipl 7)
                                     (setpsw 8)                     ; I=1
                                     (mvfc 0 1)                     ; r1 = PSW
                                     (int #x42))
                                 #x1000))))
    (steps m c 10)
    (want m "mvtipl+setpsw PSW" (rr c 1) #x07010000)
    (want m "int raises +exc-int+" (rx-exc c) +exc-int+)
    (want m "int trap-vec=#x42" (rx-trap-vec c) #x42)))

(defun test-model-differences ()
  ;; CR13 (EXTB): illegal on rxv1, writable/readable on rxv2 and rxv3
  (let ((c1 (setup :rxv1 (rx-assemble :rxv1 '((:mov.l.i 1 #xFFFF0000)
                                              (mvtc_r 1 13))
                                      #x1000))))
    (steps :rxv1 c1 5)
    (want :rxv1 "extb illegal on rxv1" (rx-exc c1) +exc-ill+))
  (dolist (m '(:rxv2 :rxv3))
    (let ((c (setup m (rx-assemble m '((:mov.l.i 1 #xFFFF0000)
                                       (mvtc_r 1 13)
                                       (mvfc 13 2)
                                       (wait))
                                   #x1000))))
      (steps m c 10)
      (want m "extb rw on rxv2/v3" (rr c 2) #xFFFF0000))))

(dolist (m (rx-models)) (test-common m))
(test-model-differences)
(summary)
