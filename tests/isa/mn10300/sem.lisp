;;;; sem.lisp - concrete execution semantics tests for MN10300 / AM33 / AM33-2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(defparameter *cpu* (make-mn10300))

(defun run-seq (bytes &optional (max-steps 32))
  (am33_2-start *cpu* #x1000 #x4000)
  (mn-load-bytes #x1000 (append bytes (enc-break)))
  (am33_2-run *cpu* max-steps))

;; 1. Dual 0x80/0x90/0xA0/0xB0 reg-reg (1B) vs imm8 (2B)
(run-seq (append (enc-mov-simm8-dn #xFB 0)      ; d0 = -5 (2B)
                 (enc-mov-dm-dn 0 1)             ; d1 = d0 = -5 (1B)
                 (enc-mov-imm8-an #x80 0)        ; a0 = 0x80 (unsigned, 2B)
                 (enc-mov-am-an 0 2)))           ; a2 = a0 = 0x80 (1B)
(mn-check "dual-mov-simm8-d0" (aref (mn10300-r *cpu*) 12) #xFFFFFFFB)
(mn-check "dual-mov-dm-dn-d1" (aref (mn10300-r *cpu*) 13) #xFFFFFFFB)
(mn-check "dual-mov-imm8-a0" (aref (mn10300-r *cpu*) 8) #x80)
(mn-check "dual-mov-am-an-a2" (aref (mn10300-r *cpu*) 10) #x80)
(mn-check "dual-pc-len" (mn10300-pc *cpu*) (+ #x1000 6))

;; 2. ALU, carry, shifts, rotates, bit ops, mul/div/div0
(run-seq (append (enc-mov-imm32-dn #x80000001 0) ; d0 = 0x80000001
                 (enc-mov-imm32-dn #x80000002 1) ; d1 = 0x80000002
                 (enc-add-dm-dn 1 0)             ; d0 = 3, C=1, V=1
                 (enc-mov-simm8-dn 10 2)
                 (enc-addc-dm-dn 2 0)            ; d0 = 3 + 10 + C(1) = 14
                 (enc-asl2-dn 0)                 ; d0 = 56
                 (enc-lsr-imm8-dn 1 0)))         ; d0 = 28
(mn-check "alu-addc-shift" (aref (mn10300-r *cpu*) 12) 28)

;; Signed multiply & divide (64-bit mdr:dn)
(run-seq (append (enc-mov-simm16-dn -1000 0)     ; d0 = -1000
                 (enc-mov-simm8-dn 7 1)          ; d1 = 7
                 (enc-mul-dm-dn 1 0)             ; mdr:d0 = -7000
                 (enc-mov-simm8-dn 3 2)          ; d2 = 3
                 (enc-div-dm-dn 2 0)))           ; d0 = -2333, mdr = -1
(mn-check "mul-div-q" (aref (mn10300-r *cpu*) 12) (wrap 32 -2333))
(mn-check "mul-div-r" (mn10300-mdr *cpu*) #xFFFFFFFF)

;; Divide by zero sets V=1 and leaves regs intact
(run-seq (append (enc-mov-simm8-dn 42 0)
                 (enc-ext-dn 0)
                 (enc-clr-dn 1)
                 (enc-div-dm-dn 1 0)))
(mn-check "div0-v-flag" (bit-at (mn10300-epsw *cpu*) 3) 1)
(mn-check "div0-d0-kept" (aref (mn10300-r *cpu*) 12) 42)

;; 3. Memory movbu/movhu, bset/bclr/btst, movm push/pop
(mem-write 32 #x3000 #x11223344 :le)
(run-seq (append (enc-mov-imm16-an #x3000 0)
                 (enc-movbu-ld-am-dn 0 0)        ; d0 = 0x44
                 (enc-movhu-ld-am-dn 0 1)        ; d1 = 0x3344
                 (enc-mov-simm8-dn #x03 2)
                 (enc-bset-dm-an 2 0)            ; mem[0x3000] = 0x47
                 (enc-mov-simm8-dn #x40 2)
                 (enc-bclr-dm-an 2 0)))          ; mem[0x3000] = 0x07
(mn-check "movbu-ld" (aref (mn10300-r *cpu*) 12) #x44)
(mn-check "movhu-ld" (aref (mn10300-r *cpu*) 13) #x3344)
(mn-check "bset-bclr-mem" (mem-read 8 #x3000 :le) #x07)

;; movm push/pop round-trip
(run-seq (append (enc-mov-simm8-dn 11 2)
                 (enc-mov-simm8-dn 22 3)
                 (enc-mov-imm8-an 33 2)
                 (enc-mov-imm8-an 44 3)
                 (enc-movm-push #xF0)            ; push d2, d3, a2, a3
                 (enc-clr-dn 2)
                 (enc-clr-dn 3)
                 (enc-movm-pop #xF0)))           ; restore d2, d3, a2, a3
(mn-check "movm-d2" (aref (mn10300-r *cpu*) 14) 11)
(mn-check "movm-d3" (aref (mn10300-r *cpu*) 15) 22)
(mn-check "movm-a2" (aref (mn10300-r *cpu*) 10) 33)
(mn-check "movm-a3" (aref (mn10300-r *cpu*) 11) 44)
(mn-check "movm-sp" (mn10300-sp *cpu*) #x4000)

;; 4. AM33 extended registers, 3-op add, swap/swaph/swhw, sat16, bsch, MAC, 0xF7 parallel
(run-seq (append (enc-am33-mov-simm8-rn 10 0)    ; r0 = 10
                 (enc-am33-mov-simm8-rn 25 1)    ; r1 = 25
                 (enc-am33-add3 0 1 2)           ; r2 = 35
                 (enc-am33-mac 0 1)              ; mcr = 250
                 (enc-am33-mov-xrm-rn 4 3)       ; r3 = mcrl = 250
                 (enc-mov-imm32-dn #x12345678 0) ; d0 (r12)
                 (enc-am33-swap 12 4)            ; r4 = 0x78563412
                 (enc-am33-swaph 12 5)           ; r5 = 0x34127856
                 (enc-am33-swhw 12 6)            ; r6 = 0x56781234
                 (enc-am33-sat16 12 7)))         ; r7 = 32767
(mn-check "am33-add3" (aref (mn10300-r *cpu*) 2) 35)
(mn-check "am33-mac" (aref (mn10300-r *cpu*) 3) 250)
(mn-check "am33-swap" (aref (mn10300-r *cpu*) 4) #x78563412)
(mn-check "am33-swaph" (aref (mn10300-r *cpu*) 5) #x34127856)
(mn-check "am33-swhw" (aref (mn10300-r *cpu*) 6) #x56781234)
(mn-check "am33-sat16" (aref (mn10300-r *cpu*) 7) 32767)

;; 0xF7 parallel add_sub: (r1 += r0) || (r3 -= r2) with parallel read-before-write
;; Set r0=5, r1=10, r2=10, r3=3; execute add_sub r0,r1, r2,r3 (also test swapping r0/r1!)
;; With r0=5, r1=10: add_sub r0,r1, r1,r0 -> r1 = 10+5 = 15, r0 = 5-10 = -5 (reads OLD r1=10!)
(run-seq (append (enc-am33-mov-simm8-rn 5 0)
                 (enc-am33-mov-simm8-rn 10 1)
                 (enc-am33-par #x20 0 1 1 0)))   ; add_sub r0,r1 || r1,r0
(mn-check "par-add-sub-r1" (aref (mn10300-r *cpu*) 1) 15)
(mn-check "par-add-sub-r0" (aref (mn10300-r *cpu*) 0) (wrap 32 -5))
(mn-check "par-nx-flag" (bit-at (mn10300-epsw *cpu*) 5) 1)

;; 5. AM33-2 IEEE 754 FPU: itof, fadd, fmul, fmadd, ftod/dtof, fsqrt, fcmp + fblt
(run-seq (append (enc-am33-mov-simm8-rn 6 0)     ; r0 = 6
                 (enc-am33-mov-simm8-rn 7 1)     ; r1 = 7
                 (enc-fpu-fmov-rm-fs 0 0)        ; fs0 = 6 (int bits)
                 (enc-fpu-fmov-rm-fs 1 1)        ; fs1 = 7 (int bits)
                 (enc-fpu-cvt #x42 0 0)          ; itof fs0 -> 6.0f
                 (enc-fpu-cvt #x42 1 1)          ; itof fs1 -> 7.0f
                 (enc-fpu-3op #x70 0 1 2)        ; fmul fs0,fs1,fs2 -> 42.0f
                 (enc-fpu-fmov-imm32-fs #x40400000 3) ; fs3 = 3.0f
                 (enc-fpu-fma #x80 0 1 3 4)      ; fmadd fs0,fs1,fs3,fs4 -> 45.0f
                 (enc-fpu-cvt #x52 4 6)          ; ftod fs4 -> fd6 = 45.0d
                 (enc-fpu-cvt #x56 6 5)          ; dtof fd6 -> fs5 = 45.0f
                 (enc-fpu-cvt #x40 5 5)          ; ftoi fs5 -> 45
                 (enc-fpu-fmov-fs-rm 5 2)        ; r2 = 45
                 (enc-fpu-2op-fs #x54 1 0)))     ; fcmp fs1(7.0), fs0(6.0) -> 6.0 < 7.0 (L=1)
(mn-check "fpu-fmadd-ftod-dtof-ftoi" (aref (mn10300-r *cpu*) 2) 45)
(mn-check "fpu-fcmp-lt" (bit-at (mn10300-fpcr *cpu*) 21) 1)
(mn-check "fpu-fcmp-eq" (bit-at (mn10300-fpcr *cpu*) 19) 0)

;; 6. Zero-overhead loop (setlb + lne) & call/retf
(let ((prog (mn-assemble
             '((mov-i8-d 0 0)       ; d0 = 0
               (mov-i8-d 5 1)       ; d1 = 5
               (setlb)              ; lar = next insn
               (add-d-d 1 0)        ; d0 += d1
               (add-i8-d -1 1)      ; d1 -= 1 (sets Z)
               (lne)                ; loop back to lar while Z=0
               (call16 sub #x00 0)  ; call sub (fast return via retf)
               (break)
               sub
               (asl2 0)             ; d0 <<= 2 -> 15 * 4 = 60
               (retf #x00 0))
             #x1000)))
  (am33_2-start *cpu* #x1000 #x4000)
  (mn-load-array #x1000 prog)
  (am33_2-run *cpu* 64)
  (mn-check "setlb-lne-call-retf" (aref (mn10300-r *cpu*) 12) 60)
  (mn-check "call-retf-sp" (mn10300-sp *cpu*) #x4000))

(mn-report "mn10300_sem")
