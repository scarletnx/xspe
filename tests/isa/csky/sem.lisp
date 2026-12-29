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
                  (csky-asm-word :ck860 'fstod.32.2   :o0 19 :o1 18)        ; fr19 = 4.0d (#x4010000000000000)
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

;;; ====================================================================
;;; Floating point under FCR, FPUv3 families, DSP, SCE, interrupt nesting
;;; ====================================================================
;;; Values: IEEE 754 encodings worked out by hand; the SCE example is the manual's [CSKY-UG].

(defun w860 (name &rest fields) (apply #'csky-asm-word :ck860 name fields))
(defun w810 (name &rest fields) (apply #'csky-asm-word :ck810 name fields))
(defun fr-of (cpu i) (aref (csky-fr cpu) i))
(defun r-of (cpu i) (aref (csky-r cpu) i))

;; halves, NaN in minNum/maxNum, conversions, fused against rounded twice
(let ((cpu (run-v2 :ck860
                   (list (w860 'fadd.16.32 :o0 3 :o1 1 :o2 2)       ; 1.5 + 2.25 = 3.75
                         (w860 'fmaxnm.16.32 :o0 4 :o1 1 :o2 5)     ; maxNum(1.5, NaN) = 1.5
                         (w860 'fhtos.32 :o0 6 :o1 1)               ; 1.5
                         (w860 'fstoh.32 :o0 7 :o1 8)               ; 65520 overflows a half: infinity
                         (w860 'fmula.32.32 :o0 10 :o1 9 :o2 9)     ; (1+u)^2 - (1+2u) rounded twice = 0
                         (w860 'ffmula.32.32 :o0 11 :o1 9 :o2 9)    ; fused: 2^-46
                         (w860 'fadd.f32.32 :o0 12 :o1 13 :o2 14)   ; (1+2, 3+4)
                         (w860 'fmovx.32.32 :o0 15 :o1 9)           ; the high half of 3F800001
                         (w860 'fins.32.32 :o0 16 :o1 1)
                         (w860 'fmovi.32.32 :o0 17 :o1a 11 :o1b 0 :o1c 0)   ; 2048 / 2^11 = 1
                         (w860 'fmovi.64.32 :o0 18 :o1a 10 :o1b 0 :o1c 1)   ; -2
                         (w860 'fmovi.16.32 :o0 19 :o1a #x20B :o1b 0 :o1c 0) ; imm8 #x80: 3072 / 2^11 = 1.5
                         (csky-asm-word :ck860 'stop.32))
                   :fregs '((1 #x3E00) (2 #x4080) (5 #x7E00) (8 #x477FF000) (9 #x3F800001) (10 #xBF800002)
                            (11 #xBF800002) (13 #x404000003F800000) (14 #x4080000040000000)
                            (16 #x1111111122223333)))))
  (chk "fadd.16" (fr-of cpu 3) #x4380)
  (chk "fmaxnm.16 nan" (fr-of cpu 4) #x3E00)
  (chk "fhtos" (fr-of cpu 6) #x3FC00000)
  (chk "fstoh overflow" (fr-of cpu 7) #x7C00)
  (chk "fmula.32" (fr-of cpu 10) 0)
  (chk "ffmula.32" (fr-of cpu 11) #x28800000)
  (chk "fadd.f32" (fr-of cpu 12) #x40E0000040400000)
  (chk "fmovx.32" (fr-of cpu 15) #x3F80)
  (chk "fins.32" (fr-of cpu 16) #x3E003333)
  (chk "fmovi.32" (fr-of cpu 17) #x3F800000)
  (chk "fmovi.64" (fr-of cpu 18) #xC000000000000000)
  (chk "fmovi.16" (fr-of cpu 19) #x3E00))

;; the signs of the fused forms: x = 2, y = 3, z = 1
(loop for (name want) in '((ffmula.32.32 #x40E00000)    ;  7
                           (ffmuls.32.32 #xC0A00000)    ; -5
                           (ffnmula.32.32 #xC0E00000)   ; -7
                           (ffnmuls.32.32 #x40A00000)   ;  5
                           (fmuls.32.32 #xC0A00000) (fnmula.32.32 #xC0E00000) (fnmuls.32.32 #x40A00000))
      do (let ((cpu (run-v2 :ck860 (list (w860 name :o0 0 :o1 1 :o2 2) (w860 'stop.32))
                            :fregs '((0 #x3F800000) (1 #x40000000) (2 #x40400000)))))
           (chk (symbol-name name) (fr-of cpu 0) want)))

;; float to integer in each rounding, saturation, NaN; comparisons with a NaN
(loop for (name in want) in '((fftoi.f32.s32.rn.32 #x40200000 2) (fftoi.f32.s32.rz.32 #xBFE00000 #xFFFFFFFF)
                              (fftoi.f32.s32.rpi.32 #x3FA00000 2) (fftoi.f32.s32.rni.32 #xBFA00000 #xFFFFFFFE)
                              (fftoi.f32.s32.rz.32 #x4F000000 #x7FFFFFFF) (fftoi.f32.u32.rz.32 #xBF800000 0)
                              (fftoi.f32.s32.rn.32 #x7FC00000 #x7FFFFFFF) (fftoi.f32.u32.rn.32 #x7FC00000 #xFFFFFFFF)
                              (fftoi.f16.s16.32 #xC200 #xFFFD) (fftofi.f32.rpi.32 #x3FA00000 #x40000000)
                              (fitof.s16.f16.32 #xFFFD #xC200))
      do (let ((cpu (run-v2 :ck860 (list (w860 name :o0 0 :o1 1) (w860 'stop.32)) :fregs `((1 ,in)))))
           (chk (format nil "~A ~X" name in) (fr-of cpu 0) want)))
(loop for (name x want) in '((fcmphz.32.32 #x00000000 0) (fcmphz.32.32 #x3F800000 1) (fcmplsz.32.32 #x80000000 1)
                             (fcmplsz.32.32 #x7FC00000 0) (fcmpnez.32.32 #x7FC00000 1) (fcmpuoz.32.32 #x7FC00000 1)
                             (fcmphsz.32.32 #x7FC00000 0))
      do (let ((cpu (run-v2 :ck860 (list (w860 name :o0 1) (w860 'stop.32)) :fregs `((1 ,x)))))
           (chk (format nil "~A ~X" name x) (csky-c-bit cpu) want)))

;; FCR: the mode, flushing (FM), the flags in FESR, an enabled exception
(defun run-fcr (fcr prog fregs)
  (run-v2 :ck860 (append (list (w860 'mtcr.32 :o0 1 :o1a 2 :o1b 1)) prog (list (w860 'stop.32)))
          :regs `((1 ,fcr)) :fregs fregs :mem (list '(120 #x200) (list #x200 (rotl 32 (second (w860 'stop.32)) 16)))))
(let ((third (list (w860 'fdiv.32.32 :o0 0 :o1 1 :o2 2))) (in '((1 #x3F800000) (2 #x40400000))))
  (chk "1/3 rn" (fr-of (run-fcr 0 third in) 0) #x3EAAAAAB)
  (chk "1/3 rz" (fr-of (run-fcr #x01000000 third in) 0) #x3EAAAAAA)
  (chk "1/3 rpi" (fr-of (run-fcr #x02000000 third in) 0) #x3EAAAAAB)
  (chk "1/3 inexact" (aref (csky-cr (run-fcr 0 third in)) 50) #x9090))
(let ((by-zero (list (w860 'fdiv.32.32 :o0 0 :o1 1 :o2 2))) (in '((0 5) (1 #xBF800000) (2 0))))
  (chk "-1/0" (fr-of (run-fcr 0 by-zero in) 0) #xFF800000)
  (chk "-1/0 flag" (aref (csky-cr (run-fcr 0 by-zero in)) 50) #x8282)
  (let ((cpu (run-fcr 2 by-zero in)))
    (chk "-1/0 trap: vector 30" (ldb (byte 8 16) (csky-psr cpu)) 30)
    (chk "-1/0 trap: epc" (csky-epc cpu) #x104)
    (chk "-1/0 trap: no result" (fr-of cpu 0) 5)))
(let ((half (list (w860 'fmul.32.32 :o0 0 :o1 1 :o2 2))) (in '((1 #x80800000) (2 #x3F000000))))
  (chk "denormal result, FM 0" (fr-of (run-fcr 0 half in) 0) #x80000000)
  (chk "denormal result, FM 1" (fr-of (run-fcr #x08000000 half in) 0) #x80800000))

;; fixed point with 16 fraction bits: FCR[20:16] = 15
(let ((cpu (run-fcr #x000F0000 (list (w860 'fftox.f32.s32.32 :o0 0 :o1 1) (w860 'fxtof.s32.f32.32 :o0 2 :o1 3)
                                     (w860 'fxtof.u16.f16.32 :o0 4 :o1 5) (w860 'fftox.f16.u32.32 :o0 6 :o1 7))
                    '((1 #xBFC00000) (3 #xFFFE8000) (5 #x8000) (7 #x3800)))))
  (chk "fftox -1.5" (fr-of cpu 0) #xFFFE8000)
  (chk "fxtof -1.5" (fr-of cpu 2) #xBFC00000)
  (chk "fxtof.u16.f16 0.5" (fr-of cpu 4) #x3800)
  (chk "fftox.f16.u32 0.5" (fr-of cpu 6) #x8000))

;; memory: multi forms, write-back, literals, pairs
(let ((cpu (run-v2 :ck860
                   (list (w860 'fldmu.32.32 :o0a 2 :o0b 30 :o1 1)   ; 3 registers from fr30: two exist
                         (w860 'fldm.16.32 :o0a 1 :o0b 4 :o1 2)
                         (w860 'fstmu.64.32 :o0a 1 :o0b 30 :o1 3)
                         (w860 'flrw.64.32 :o0a 0 :o0b 9 :o1a 0 :o1b 3) ; (#x10C + 12) = #x118
                         (w860 'fmfvr.64.32 :o0 4 :o1 5 :o2 9)
                         (w860 'stop.32) #x7788 #x5566 #x3344 #x1122)
                   :regs '((1 #x200) (2 #x202) (3 #x300)) :mem '((#x200 #x11112222) (#x204 #x33334444)))))
  (chk "fldmu.32" (list (fr-of cpu 30) (fr-of cpu 31) (r-of cpu 1)) '(#x11112222 #x33334444 #x208))
  (chk "fldm.16" (list (fr-of cpu 4) (fr-of cpu 5)) '(#x1111 #x4444))
  (chk "fstmu.64" (list (csky-mem-r32 cpu #x300) (csky-mem-r32 cpu #x308) (r-of cpu 3)) '(#x11112222 #x33334444 #x310))
  (chk "flrw.64, fmfvr.64" (list (r-of cpu 4) (r-of cpu 5)) '(#x55667788 #x11223344)))

;; FPUv2: a single keeps the high half, the paired forms use both; fcmpzls is "lower or same"
(let ((cpu (run-v2 :ck810
                   (list (w810 'fadds.32 :o0 0 :o1 1 :o2 2) (w810 'fnmscm.32 :o0 3 :o1 1 :o2 2)
                         (w810 'fcmpzlss.32 :o0 4) (w810 'fmfvrh.32 :o0 5 :o1 0) (w810 'fdtos.32 :o0 6 :o1 7)
                         (w810 'stop.32))
                   :fregs '((0 #xABCD000000000000) (1 #x4000000040000000) (2 #x3F80000040400000)
                            (3 #x3F8000003F800000) (4 0) (7 #x3FF8000000000000)))))
  (chk "fadds keeps" (fr-of cpu 0) #xABCD000040A00000)
  (chk "fnmscm" (fr-of cpu 3) #xC0400000C0E00000)       ; -(2*1) - 1, -(2*3) - 1
  (chk "fcmpzlss 0" (csky-c-bit cpu) 1)
  (chk "fmfvrh" (r-of cpu 5) #xABCD0000)
  (chk "fdtos" (fr-of cpu 6) #x3FC00000))

;; DSP
(let ((cpu (run-v2 :ck810
                   (list (w810 'muls.32 :o0 1 :o1 2) (w810 'mfhi.32 :o0 10) (w810 'mflo.32 :o0 11)   ; -2 * 3
                         (w810 'mulsa.32 :o0 3 :o1 3) (w810 'mflo.32 :o0 12) (w810 'mfhi.32 :o0 13)  ; + 2^32
                         (w810 'mtlo.32 :o0 4) (w810 'mulsha.32 :o0 5 :o1 5) (w810 'mflo.32 :o0 16)  ; 7FFFFFFF + 1
                         (w810 'mflos.32 :o0 17) (w810 'mvtc.32) (w810 'mvc.32 :o0 18)
                         (w810 'vmulsh.32 :o0 6 :o1 7) (w810 'mfhi.32 :o0 19) (w810 'mflo.32 :o0 20)
                         (w810 'mulsw.32 :o0 21 :o1 8 :o2 9)                                         ; (-1 * 65537) >> 16
                         (w810 'stop.32))
                   :regs '((1 #xFFFFFFFE) (2 3) (3 #x10000) (4 #x7FFFFFFF) (5 1) (6 #x0002FFFF) (7 #x00030004)
                           (8 #xFFFF) (9 #x10001)))))
  (chk "muls" (list (r-of cpu 10) (r-of cpu 11)) '(#xFFFFFFFF #xFFFFFFFA))
  (chk "mulsa" (list (r-of cpu 13) (r-of cpu 12)) '(0 #xFFFFFFFA))
  (chk "mulsha" (list (r-of cpu 16) (r-of cpu 17) (r-of cpu 18)) '(#x80000000 0 1))
  (chk "vmulsh" (list (r-of cpu 19) (r-of cpu 20)) '(6 #xFFFFFFFC))
  (chk "mulsw" (r-of cpu 21) #xFFFFFFFE))

;; SCE 0101 with C = 0: the manual's example writes r3 and r7 and leaves r1 and r5
(let ((cpu (run-v2 :ck810
                   (list (w810 'sce.32 :o0 5) (w810 'mov.32 :o0 1 :o1 0) (w810 'mov.32 :o0 3 :o1 2)
                         (w810 'mov.32 :o0 5 :o1 4) (w810 'mov.32 :o0 7 :o1 6) (w810 'mov.32 :o0 8 :o1 0)
                         (w810 'stop.32))
                   :regs '((0 10) (1 11) (2 12) (3 13) (4 14) (5 15) (6 16) (7 17)))))
  (chk "sce" (list (r-of cpu 1) (r-of cpu 3) (r-of cpu 5) (r-of cpu 7) (r-of cpu 8)) '(11 12 15 16 10)))

;; NIE, IPUSH, IPOP, NIR
(let ((cpu (run-v2 :ck803
                   (list (csky-asm-hword :ck803 'nie.16) (csky-asm-hword :ck803 'ipush.16)
                         (csky-asm-word :ck803 'movi.32 :o0 13 :o1 0) (csky-asm-word :ck803 'movi.32 :o0 0 :o1 0)
                         (csky-asm-hword :ck803 'ipop.16) (csky-asm-hword :ck803 'nir.16))
                   :regs '((0 1) (1 2) (2 3) (3 4) (12 5) (13 6)) :steps 5)))
  (chk "ipush/ipop" (list (r-of cpu 0) (r-of cpu 13) (r-of cpu 14)) (list 1 6 #x7F8))
  (chk "ipush order" (list (csky-mem-r32 cpu #x7E0) (csky-mem-r32 cpu #x7F0) (csky-mem-r32 cpu #x7F4)) '(1 5 6))
  (chk "nie opens" (logand (csky-psr cpu) #x140) #x140)
  (setf (aref (csky-mem cpu) #x7FD) 2)                  ; the stacked EPC becomes #x200
  (ck803-run cpu 1)
  (chk "nir" (list (csky-pc cpu) (r-of cpu 14) (csky-psr cpu)) (list #x200 #x800 0)))

;; user mode: MTCR of bank 0 is privileged; a misaligned load leaves its register alone
(let ((cpu (run-v2 :ck803 (list (csky-asm-word :ck803 'psrclr.32 :o0 0) (csky-asm-word :ck803 'ld.w.32 :o0 2 :o1 1 :o2 0))
                   :regs '((1 #x201) (2 77)) :steps 2)))
  (chk "misaligned" (list (r-of cpu 2) (ldb (byte 8 16) (csky-psr cpu))) '(77 1)))
(let ((cpu (run-v2 :ck803 (list (csky-asm-word :ck803 'mtcr.32 :o0 1 :o1a 0 :o1b 0) (csky-asm-word :ck803 'rte.32))
                   :regs '((1 #x100)) :steps 2)))
  (chk "privilege" (ldb (byte 8 16) (csky-psr cpu)) 5))

;; refused by name
(loop for (name code) in `((wsc.32 ,+refused-trust+) (cprgr.32 ,+refused-coprocessor+) (mula.u32.32 ,+refused-unsourced+))
      do (let ((cpu (run-v2 :ck860 (list (w860 name)))))
           (chk (symbol-name name) (list (csky-stop cpu) (csky-refused cpu)) (list 3 code))))
(summary "csky_sem")
