;;;; sem.lisp - concrete semantic tests for C-SKY ABIv1 (CK610), ABIv2 (CK801..CK860) and FPUv2/FPUv3.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

;;; ====================================================================
;;; 1. ABIv1 (CK610) semantics
;;; ====================================================================

(let ((cpu (run-v1
            (list (csky-asm-hword :ck610 'v1.movi :o0 2 :o1 40)        ; r2 = 40
                  (csky-asm-hword :ck610 'v1.movi :o0 3 :o1 15)        ; r3 = 15
                  (csky-asm-hword :ck610 'v1.addu :o0 2 :o1 3)         ; r2 = 55
                  (csky-asm-hword :ck610 'v1.subi :o0 2 :o1 4)         ; r2 = 50 (oimm=5)
                  (csky-asm-hword :ck610 'v1.mult :o0 2 :o1 3)         ; r2 = 750
                  (csky-asm-hword :ck610 'v1.movi :o0 1 :o1 10)        ; r1 = 10
                  (csky-asm-hword :ck610 'v1.divu :o0 2)               ; r2 = 75
                  (csky-asm-hword :ck610 'v1.ixw  :o0 2 :o1 3)         ; r2 = 75 + 60 = 135
                  (csky-asm-hword :ck610 'v1.stop)))))
  (chk "v1-arith-r2" (aref (csky-r cpu) 2) 135)
  (chk "v1-arith-stop" (csky-stop cpu) 1))

;; ABIv1 carry, compare, conditional ops, shifts, bit ops
(let ((cpu (run-v1
            (list (csky-asm-hword :ck610 'v1.setc)
                  (csky-asm-hword :ck610 'v1.mvc  :o0 4)               ; r4 = 1
                  (csky-asm-hword :ck610 'v1.inct :o0 4)               ; r4 = 2
                  (csky-asm-hword :ck610 'v1.clrc)
                  (csky-asm-hword :ck610 'v1.mvcv :o0 5)               ; r5 = 1
                  (csky-asm-hword :ck610 'v1.movf :o0 6 :o1 4)         ; r6 = 2
                  (csky-asm-hword :ck610 'v1.bseti :o0 6 :o1 8)        ; r6 = #x102
                  (csky-asm-hword :ck610 'v1.btsti :o0 6 :o1 8)        ; C = 1
                  (csky-asm-hword :ck610 'v1.ff1  :o0 6)               ; ff1(#x102) = 23
                  (csky-asm-hword :ck610 'v1.bmaski :o0 7 :o1 12)      ; r7 = #xFFF
                  (csky-asm-hword :ck610 'v1.neg  :o0 5)               ; r5 = -1 (#xFFFFFFFF)
                  (csky-asm-hword :ck610 'v1.abs  :o0 5)               ; r5 = 1
                  (csky-asm-hword :ck610 'v1.stop)))))
  (chk "v1-cbit" (csky-c-bit cpu) 1)
  (chk "v1-r4" (aref (csky-r cpu) 4) 2)
  (chk "v1-r5" (aref (csky-r cpu) 5) 1)
  (chk "v1-ff1" (aref (csky-r cpu) 6) 23)
  (chk "v1-bmaski" (aref (csky-r cpu) 7) #xFFF))

;; ABIv1 addc / subc 64-bit arithmetic
(let ((cpu (run-v1
            (list (csky-asm-hword :ck610 'v1.clrc)
                  (csky-asm-hword :ck610 'v1.addc :o0 2 :o1 4)         ; r2 = 0xFFFFFFFF + 1 = 0, C=1
                  (csky-asm-hword :ck610 'v1.addc :o0 3 :o1 5)         ; r3 = 1 + 2 + 1 = 4, C=0
                  (csky-asm-hword :ck610 'v1.setc)
                  (csky-asm-hword :ck610 'v1.subc :o0 6 :o1 7)         ; r6 = 10 - 3 = 7, C=1
                  (csky-asm-hword :ck610 'v1.stop))
            :regs '((2 #xFFFFFFFF) (3 1) (4 1) (5 2) (6 10) (7 3)))))
  (chk "v1-addc-lo" (aref (csky-r cpu) 2) 0)
  (chk "v1-addc-hi" (aref (csky-r cpu) 3) 4)
  (chk "v1-subc" (aref (csky-r cpu) 6) 7)
  (chk "v1-subc-c" (csky-c-bit cpu) 1))

;; ABIv1 memory load/store, lrw, ldm/stm, bsr/rts
(let ((cpu (run-v1
            (list (csky-asm-hword :ck610 'v1.lrw :o0 2 :o1 4)          ; pc=#x100 -> (#x102 + 16)&~3 = #x110
                  (csky-asm-hword :ck610 'v1.st.w :o0 2 :o1 0 :o2 1)   ; mem[sp+4] = r2
                  (csky-asm-hword :ck610 'v1.ld.w :o0 3 :o1 0 :o2 1)   ; r3 = mem[sp+4]
                  (csky-asm-hword :ck610 'v1.bsr :o0 2)                ; pc=#x106 -> target=#x108+4=#x10C, r15=#x108
                  (csky-asm-hword :ck610 'v1.stop)                     ; #x108
                  (csky-asm-hword :ck610 'v1.nop)                      ; #x10A
                  (csky-asm-hword :ck610 'v1.addi :o0 3 :o1 9)         ; #x10C: r3 += 10
                  (csky-asm-hword :ck610 'v1.rts))                     ; #x10E: return to #x108
            :mem '((#x110 #x12345678)))))
  (chk "v1-lrw" (aref (csky-r cpu) 2) #x12345678)
  (chk "v1-ldw-bsr-rts" (aref (csky-r cpu) 3) #x12345682))

;; ABIv1 trap + rte + mfcr/mtcr + psrset/psrclr
(let ((cpu (run-v1
            (list (csky-asm-hword :ck610 'v1.mtcr :o0 2 :o1 1)         ; VBR = #x400
                  (csky-asm-hword :ck610 'v1.psrset :o0 1)             ; set IE
                  (csky-asm-hword :ck610 'v1.trap :o0 0)               ; trap 0 -> vec 16 -> mem[#x440]
                  (csky-asm-hword :ck610 'v1.addi :o0 3 :o1 0)         ; r3 += 1 after rte
                  (csky-asm-hword :ck610 'v1.stop))
            :regs '((2 #x400) (3 10))
            :mem (list (list #x440 #x200)
                       (list #x200 (logior (csky-asm-hword :ck610 'v1.addi :o0 3 :o1 4)
                                           (ash (csky-asm-hword :ck610 'v1.rte) 16)))))))
  (chk "v1-trap-rte-r3" (aref (csky-r cpu) 3) 16)
  (chk "v1-trap-rte-ie" (ldb (byte 1 6) (csky-psr cpu)) 1))

;;; ====================================================================
;;; 2. ABIv2 (CK801, CK803, CK810, CK860) integer, memory, flow & sys
;;; ====================================================================

;; Mixed 16-bit and 32-bit fetch/exec on CK801
(let ((cpu (run-v2 :ck801
            (list (csky-asm-hword :ck801 'movi.16 :o0 0 :o1 100)       ; r0 = 100 (2B)
                  (csky-asm-hword :ck801 'movi.16 :o0 1 :o1 23)        ; r1 = 23  (2B)
                  (csky-asm-word  :ck801 'addu.32 :o0 2 :o1 0 :o2 1)   ; r2 = 123 (4B)
                  (csky-asm-hword :ck801 'subu.16.2 :o0 3 :o1 2 :o2 1) ; r3 = 100 (2B)
                  (csky-asm-hword :ck801 'mult.16 :o0 3 :o1 1)         ; r3 = 2300 (2B)
                  (csky-asm-word  :ck801 'stop.32)))))
  (chk "ck801-addu32" (aref (csky-r cpu) 2) 123)
  (chk "ck801-mult16" (aref (csky-r cpu) 3) 2300)
  (chk "ck801-stop" (csky-stop cpu) 1))

;; CK803: 32-bit ALU, bitfields (zext/sext/ins), revb/revh/brev/ff0/ff1, divs/divu, ldr/str, ldex/stex, push/pop
(let ((cpu (run-v2 :ck803
            (list (csky-asm-word :ck803 'movih.32 :o0 1 :o1 #x1234)
                  (csky-asm-word :ck803 'ori.32   :o0 1 :o1 1 :o2 #x5678) ; r1 = #x12345678
                  (csky-asm-word :ck803 'revb.32  :o0 2 :o1 1)            ; r2 = #x78563412
                  (csky-asm-word :ck803 'revh.32  :o0 3 :o1 1)            ; r3 = #x34127856
                  (csky-asm-word :ck803 'zext.32  :o0 4 :o1 1 :o2 15 :o3 8) ; r4 = #x56
                  (csky-asm-word :ck803 'sext.32  :o0 5 :o1 1 :o2 7 :o3 0)  ; r5 = #x78
                  (csky-asm-word :ck803 'ins.32   :o0 1 :o1 4 :o2 7 :o3 16) ; insert #x56 at bits 23..16 -> #x12565678
                  (csky-asm-word :ck803 'movi.32  :o0 6 :o1 100)
                  (csky-asm-word :ck803 'movi.32  :o0 7 :o1 7)
                  (csky-asm-word :ck803 'divu.32  :o0 8 :o1 6 :o2 7)        ; r8 = 14
                  (csky-asm-word :ck803 'subu.32  :o0 9 :o1 0 :o2 6)        ; r9 = -100
                  (csky-asm-word :ck803 'divs.32  :o0 10 :o1 9 :o2 7)       ; r10 = -14 (#xFFFFFFF2)
                  (csky-asm-word :ck803 'ff1.32   :o0 11 :o1 6)             ; ff1(100=#x64) = 25
                  (csky-asm-word :ck803 'ff0.32   :o0 12 :o1 9)             ; ff0(-100=#xFFFFFF9C) = 25
                  (csky-asm-word :ck803 'stop.32)))))
  (chk "ck803-revb" (aref (csky-r cpu) 2) #x78563412)
  (chk "ck803-revh" (aref (csky-r cpu) 3) #x34127856)
  (chk "ck803-zext" (aref (csky-r cpu) 4) #x56)
  (chk "ck803-sext" (aref (csky-r cpu) 5) #x78)
  (chk "ck803-ins"  (aref (csky-r cpu) 1) #x12565678)
  (chk "ck803-divu" (aref (csky-r cpu) 8) 14)
  (chk "ck803-divs" (aref (csky-r cpu) 10) #xFFFFFFF2)
  (chk "ck803-ff1"  (aref (csky-r cpu) 11) 25)
  (chk "ck803-ff0"  (aref (csky-r cpu) 12) 25))

;; CK807: indexed load/store (str.w/ldr.w), ldex.w/stex.w, push.16/pop.16, bsr.32/rts.16, bnez.32
(let ((cpu (run-v2 :ck807
            (list (csky-asm-word :ck807 'movi.32 :o0 4 :o1 #xAA)          ; #x100 r4 = #xAA
                  (csky-asm-word :ck807 'movi.32 :o0 5 :o1 #xBB)          ; #x104 r5 = #xBB
                  (csky-asm-word :ck807 'movi.32 :o0 1 :o1 #x500)         ; #x108 base
                  (csky-asm-word :ck807 'movi.32 :o0 2 :o1 3)             ; #x10C idx = 3
                  (csky-asm-word :ck807 'str.w.32 :o0 4 :o1 1 :o2a 2 :o2b 4) ; #x110 mem[#x500 + 3<<2] = #xAA
                  (csky-asm-word :ck807 'ldr.w.32 :o0 6 :o1 1 :o2a 2 :o2b 4) ; #x114 r6 = #xAA
                  (csky-asm-word :ck807 'ldex.w.32 :o0 7 :o1 1 :o2 3)     ; #x118 r7 = #xAA, reserve #x50C
                  (csky-asm-word :ck807 'stex.w.32 :o0 5 :o1 1 :o2 3)     ; #x11C mem[#x50C] = #xBB, r5 = 1
                  (csky-asm-word :ck807 'ld.w.32   :o0 8 :o1 1 :o2 3)     ; #x120 r8 = #xBB
                  (csky-asm-hword :ck807 'push.16 :o0 2)                  ; #x124 push r4-r5
                  (csky-asm-hword :ck807 'movi.16 :o0 4 :o1 0)            ; #x126 r4 = 0
                  (csky-asm-hword :ck807 'movi.16 :o0 5 :o1 0)            ; #x128 r5 = 0
                  (csky-asm-hword :ck807 'pop.16  :o0 2)                  ; #x12A pop r4-r5
                  (csky-asm-word  :ck807 'stop.32)))))
  (chk "ck807-ldr" (aref (csky-r cpu) 6) #xAA)
  (chk "ck807-stex-ok" (aref (csky-r cpu) 5) 1)
  (chk "ck807-stex-mem" (aref (csky-r cpu) 8) #xBB)
  (chk "ck807-push-pop-r4" (aref (csky-r cpu) 4) #xAA)
  (chk "ck807-push-pop-sp" (aref (csky-r cpu) 14) #x800))

;; CK860: bnezad loop & mul.u32 64-bit result
(let ((cpu (run-v2 :ck860
            (list (csky-asm-word :ck860 'movi.32 :o0 1 :o1 5)             ; #x100: r1 = 5
                  (csky-asm-word :ck860 'movi.32 :o0 2 :o1 0)             ; #x104: r2 = 0
                  (csky-asm-word :ck860 'addu.32 :o0 2 :o1 2 :o2 1)       ; #x108: r2 += r1
                  (csky-asm-word :ck860 'bnezad.32 :o0 1 :o1 #xFFFE)      ; #x10C: if (--r1 != 0) goto #x108 (-4)
                  (csky-asm-word :ck860 'movih.32 :o0 4 :o1 #x0001)       ; #x110: r4 = #x10000
                  (csky-asm-word :ck860 'mul.u32.32 :o0 6 :o1 4 :o2 4)    ; #x114: r6:r7 = #x100000000
                  (csky-asm-word :ck860 'stop.32)))))
  (chk "ck860-bnezad-sum" (aref (csky-r cpu) 2) 15)
  (chk "ck860-mulu32-lo" (aref (csky-r cpu) 6) 0)
  (chk "ck860-mulu32-hi" (aref (csky-r cpu) 7) 1))

;;; ====================================================================
;;; 3. FPUv2 (CK810) and FPUv3 (CK860) IEEE 754 tests
;;; ====================================================================

;; CK810 FPUv2: single & double arithmetic, sqrt, comparisons, int<->float
(let ((cpu (run-v2 :ck810
            (list (csky-asm-word :ck810 'fadds.32 :o0 3 :o1 1 :o2 2)      ; fr3 = 1.5f + 2.25f = 3.75f (#x40700000)
                  (csky-asm-word :ck810 'fmuls.32 :o0 4 :o1 3 :o2 2)      ; fr4 = 3.75f * 2.25f = 8.4375f (#x41070000)
                  (csky-asm-word :ck810 'fsqrts.32 :o0 5 :o1 6)           ; fr5 = sqrt(9.0f) = 3.0f (#x40400000)
                  (csky-asm-word :ck810 'fcmplts.32 :o0 1 :o1 2)          ; 1.5 < 2.25 -> C = 1
                  (csky-asm-word :ck810 'faddd.32 :o0 9 :o1 7 :o2 8)      ; fr9 = 1.5d + 2.5d = 4.0d (#x4010000000000000)
                  (csky-asm-word :ck810 'fdtosi.rz.32 :o0 10 :o1 9)       ; fr10 = 4
                  (csky-asm-word :ck810 'fmfvrl.32 :o0 1 :o1 10)          ; r1 = 4
                  (csky-asm-word :ck810 'stop.32))
            :fregs (list (list 1 #x3FC00000)                              ; 1.5f
                         (list 2 #x40100000)                              ; 2.25f
                         (list 6 #x41100000)                              ; 9.0f
                         (list 7 #x3FF8000000000000)                      ; 1.5d
                         (list 8 #x4004000000000000)))))                  ; 2.5d
  (chk "ck810-fadds" (ldb (byte 32 0) (aref (csky-fr cpu) 3)) #x40700000)
  (chk "ck810-fmuls" (ldb (byte 32 0) (aref (csky-fr cpu) 4)) #x41070000)
  (chk "ck810-fsqrts" (ldb (byte 32 0) (aref (csky-fr cpu) 5)) #x40400000)
  (chk "ck810-fcmplts" (csky-c-bit cpu) 1)
  (chk "ck810-faddd" (aref (csky-fr cpu) 9) #x4010000000000000)
  (chk "ck810-fdtosi" (aref (csky-r cpu) 1) 4))

;; CK860 FPUv3: 32 FP regs (using high regs fr16..fr22), fadd.32, fmul.64, fstod, fftoi, fmfvr.32.1
(let ((cpu (run-v2 :ck860
            (list (csky-asm-word :ck860 'fadd.32.32 :o0 18 :o1 16 :o2 17) ; fr18 = 2.5f + 1.5f = 4.0f (#x40800000)
                  (csky-asm-word :ck860 'fstod.32   :o0 19 :o1 18)        ; fr19 = 4.0d (#x4010000000000000)
                  (csky-asm-word :ck860 'fmul.64.32 :o0 20 :o1 19 :o2 19) ; fr20 = 16.0d (#x4030000000000000)
                  (csky-asm-word :ck860 'fsqrt.64.32 :o0 21 :o1 20)       ; fr21 = 4.0d
                  (csky-asm-word :ck860 'fftoi.f64.s32.rz.32 :o0 22 :o1 20) ; fr22 = 16
                  (csky-asm-word :ck860 'fmfvr.32.1.32 :o0 3 :o1 22)      ; r3 = 16
                  (csky-asm-word :ck860 'stop.32))
            :fregs (list (list 16 #x40200000)                             ; 2.5f
                         (list 17 #x3FC00000)))))                         ; 1.5f
  (chk "ck860-fadd32" (ldb (byte 32 0) (aref (csky-fr cpu) 18)) #x40800000)
  (chk "ck860-fstod"  (aref (csky-fr cpu) 19) #x4010000000000000)
  (chk "ck860-fmul64" (aref (csky-fr cpu) 20) #x4030000000000000)
  (chk "ck860-fsqrt64" (aref (csky-fr cpu) 21) #x4010000000000000)
  (chk "ck860-fftoi"  (aref (csky-r cpu) 3) 16))

(summary "csky_sem")
