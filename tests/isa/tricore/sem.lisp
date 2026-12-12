;;;; sem.lisp - Infineon TriCore concrete execution tests across TC1.3 .. TC1.6.2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(defun check-eq (label got want)
  (unless (eql got want)
    (error "FAIL ~A: got #x~X (~D), want #x~X (~D)" label got got want want)))

(defun run-tc-prog (model forms &key (org #x1000) (max-steps 200) init)
  (let ((cpu (make-tricore))
        (bytes (tc-assemble forms org)))
    (tc-write-code org bytes)
    (ecase model
      (tc13  (tc13-start cpu org))
      (tc131 (tc131-start cpu org))
      (tc16  (tc16-start cpu org))
      (tc161 (tc161-start cpu org))
      (tc162 (tc162-start cpu org)))
    (when init (funcall init cpu))
    (let ((steps (ecase model
                   (tc13  (tc13-run cpu max-steps))
                   (tc131 (tc131-run cpu max-steps))
                   (tc16  (tc16-run cpu max-steps))
                   (tc161 (tc161-run cpu max-steps))
                   (tc162 (tc162-run cpu max-steps)))))
      (values cpu steps))))

(defun test-alu-and-flags ()
  ;; Mixed 16-bit & 32-bit ALU, signed/unsigned saturation, carry/overflow/sticky PSW flags
  (multiple-value-bind (cpu steps)
      (run-tc-prog 'tc162
        '((sc.mov :const8 10)                       ; D15 = 10
          (src.mov :s1d 1 :const4 5)                ; D1 = 5
          (srr.add-a15 :s1d 2 :s2 1)                ; D2 = D15 + D1 = 15
          (srr.sub :s1d 2 :s2 1)                    ; D2 = 15 - 5 = 10
          (srr.mul :s1d 2 :s2 1)                    ; D2 = 10 * 5 = 50
          (rlc.mov-h :d 3 :const16 #x7FFF)          ; D3 = 0x7FFF0000
          (rlc.addi  :d 3 :s1 3 :const16 #x7FFF)    ; D3 = 0x7FFF7FFF (no overflow)
          (rc.adds   :d 4 :s1 3 :const9 100)        ; D4 = 0x7FFF7FFF + 100 -> 0x7FFF8063 (no sat)
          (rlc.mov-h :d 5 :const16 #x7FFF)          ; D5 = 0x7FFF0000
          (rc.add    :d 5 :s1 5 :const9 0)
          (rlc.mov-h :d 6 :const16 #x0001)          ; D6 = 0x00010000
          (rr.adds   :d 7 :s1 5 :s2 6)              ; D7 = sat32s(0x80000000) = 0x7FFFFFFF, V=1, SV=1
          ;; 64-bit add using ADDX + ADDC
          (rlc.mov   :d 8 :const16 -1)              ; D8 = 0xFFFFFFFF
          (rc.addx   :d 8 :s1 8 :const9 2)          ; D8 = 1, C=1
          (rlc.mov-u :d 9 :const16 10)
          (rc.addc   :d 9 :s1 9 :const9 5)          ; D9 = 10 + 5 + C(1) = 16
          ;; Logical, shifts, bitfield, bitcount
          (rlc.mov-u :d 10 :const16 #xABCD)
          (rc.sh     :d 11 :s1 10 :const9 4)        ; D11 = 0xABCD0
          (rc.sh     :d 11 :s1 11 :const9 #x1FC)    ; shift by -4 -> 0xABCD
          (rrpw.extr-u :d 12 :s1 10 :pos 4 :width 8); D12 = #xBC
          (rrpw.insert :d 13 :s1 10 :s2 1 :pos 8 :width 4) ; D13 = #xA5CD
          (rr.clz    :d 14 :s1 10)                  ; clz(0x0000ABCD) = 16
          (rr.popcnt-w :d 1 :s1 10)                 ; popcnt(0xABCD) = 10
          (rc.syscall :const9 1)))
    (declare (ignore steps))
    (check-eq "alu-exc" (tricore-exc cpu) +exc-syscall+)
    (check-eq "alu-tin" (tricore-tin cpu) 1)
    (check-eq "alu-d2"  (aref (tricore-d cpu) 2) 50)
    (check-eq "alu-d4"  (aref (tricore-d cpu) 4) #x7FFF8063)
    (check-eq "alu-d7-sat" (aref (tricore-d cpu) 7) #x7FFFFFFF)
    (check-eq "alu-sv"  (bit-at (tricore-psw cpu) 29) 1)
    (check-eq "alu-d8"  (aref (tricore-d cpu) 8) 1)
    (check-eq "alu-d9"  (aref (tricore-d cpu) 9) 16)
    (check-eq "alu-d11" (aref (tricore-d cpu) 11) #xABCD)
    (check-eq "alu-d12" (aref (tricore-d cpu) 12) #xBC)
    (check-eq "alu-d13" (aref (tricore-d cpu) 13) #xA5CD)
    (check-eq "alu-d14-clz" (aref (tricore-d cpu) 14) 16)
    (check-eq "alu-d1-popcnt" (aref (tricore-d cpu) 1) 10)))

(defun test-mem-and-atomics ()
  ;; BOL, BO shortoff/preinc/postinc, ABS 18-bit, ADDSC.A, SWAP.W, CMPSWAP.W
  (multiple-value-bind (cpu steps)
      (run-tc-prog 'tc162
        '((rlc.movh-a :d 2 :const16 #x0000)
          (bol.lea-longoff :s1d 2 :s2 2 :off16 #x4000)      ; A2 = 0x4000
          (rlc.mov-u :d 1 :const16 #x1234)
          (rlc.addih :d 1 :s1 1 :const16 #xDEAD)            ; D1 = #xDEAD1234
          (bo.st-w-postinc :s1d 1 :s2 2 :off10 4)           ; mem[0x4000]=0xDEAD1234, A2=0x4004
          (rlc.mov-u :d 2 :const16 #xBEEF)
          (bo.st-w-preinc  :s1d 2 :s2 2 :off10 4)           ; A2=0x4008, mem[0x4008]=0x0000BEEF
          (bol.ld-w-longoff :s1d 3 :s2 2 :off16 #xFFF8)     ; D3 = mem[0x4008 - 8] = 0xDEAD1234
          (bol.ld-h-longoff :s1d 4 :s2 2 :off16 #xFFFA)     ; D4 = sext16(0xDEAD) = 0xFFFFDEAD
          (bol.ld-hu-longoff :s1d 5 :s2 2 :off16 #xFFFA)    ; D5 = zext16(0xDEAD) = 0x0000DEAD
          ;; ABS 18-bit store/load at address 0x00003020
          (abs.st-w :s1d 1 :off18 #x3020)
          (abs.ld-w :s1d 6 :off18 #x3020)
          ;; SWAP.W at A2 (0x4008): currently 0xBEEF -> swap with 0x5555
          (rlc.mov-u :d 7 :const16 #x5555)
          (bo.swap-w-shortoff :s1d 7 :s2 2 :off10 0)        ; D7 = 0xBEEF, mem[0x4008] = 0x5555
          ;; CMPSWAP.W using E8 (D8=new=#x7777, D9=expected=#x5555) -> succeeds
          (rlc.mov-u :d 8 :const16 #x7777)
          (rlc.mov-u :d 9 :const16 #x5555)
          (bo.cmpswap-w-shortoff :s1d 8 :s2 2 :off10 0)     ; D8 = old(#x5555), mem[0x4008] = #x7777
          (bo.ld-w-shortoff :s1d 10 :s2 2 :off10 0)         ; D10 = #x7777
          ;; ADDSC.A: A3 = A2 + (D11 << 2) where D11 = 3 -> 0x4008 + 12 = 0x4014
          (src.mov :s1d 11 :const4 3)
          (rr.addsc-a :d 3 :s2 2 :s1 11 :n 2)
          (rc.syscall :const9 2)))
    (declare (ignore steps))
    (check-eq "mem-exc" (tricore-exc cpu) +exc-syscall+)
    (check-eq "mem-a2"  (aref (tricore-a cpu) 2) #x4008)
    (check-eq "mem-d3"  (aref (tricore-d cpu) 3) #xDEAD1234)
    (check-eq "mem-d4"  (aref (tricore-d cpu) 4) #xFFFFDEAD)
    (check-eq "mem-d5"  (aref (tricore-d cpu) 5) #x0000DEAD)
    (check-eq "mem-d6-abs" (aref (tricore-d cpu) 6) #xDEAD1234)
    (check-eq "mem-d7-swap" (aref (tricore-d cpu) 7) #xBEEF)
    (check-eq "mem-d8-cmpswap" (aref (tricore-d cpu) 8) #x5555)
    (check-eq "mem-d10-after" (aref (tricore-d cpu) 10) #x7777)
    (check-eq "mem-a3-addsca" (aref (tricore-a cpu) 3) #x4014)))

(defun test-mul-div-and-csa ()
  ;; 64-bit MUL, MADD/MSUB, DIV/DIV.U, CSA CALL/RET upper context save/restore, LOOP, MFCR/MTCR
  (multiple-value-bind (cpu steps)
      (run-tc-prog 'tc162
        '((rlc.mov-u :d 1 :const16 1000)
          (rlc.mov-u :d 2 :const16 30)
          (rr2.mul-32 :d 3 :s1 1 :s2 2)                     ; D3 = 30000
          (rrr2.madd-32 :d 4 :s3 3 :s1 1 :s2 2)             ; D4 = 30000 + 30000 = 60000
          (rrr2.msub-32 :d 5 :s3 4 :s1 2 :s2 2)             ; D5 = 60000 - 900 = 59100
          ;; Signed DIV: -100 / 7 -> q=-14, r=-2
          (rlc.mov   :d 6 :const16 -100)
          (src.mov   :s1d 7 :const4 7)
          (rr.div    :d 0 :s1 6 :s2 7)                      ; D0 = -14 (#xFFFFFFF2), D1 = -2 (#xFFFFFFFE)
          ;; Set upper context D8 = #x1111 before CALL; callee clobbers D8 = #x9999; RET restores D8
          (rlc.mov-u :d 8 :const16 #x1111)
          (b.call    :disp24 callee)
          ;; Read CPU_ID via MFCR
          (rlc.mfcr  :d 10 :const16 #xFE18)
          ;; LOOP A4=4 times: add 10 to D11 -> 5 iterations (4,3,2,1,0) = 50
          (src.mov-a :s1d 4 :const4 4)
          (src.mov   :s1d 11 :const4 0)
          loop-top
          (rc.add    :d 11 :s1 11 :const9 10)
          (brr.loop  :s2 4 :disp15 loop-top)
          (rc.syscall :const9 3)
          callee
          (rlc.mov-u :d 8 :const16 #x9999)                  ; clobber saved upper register
          (rlc.mov-u :d 2 :const16 #xCAFE)                  ; return value in lower register D2
          (sr.ret    :s1d 0))
        :init (lambda (cpu)
                ;; Initialise 2-entry CSA free list at 0x00008000 (link=#x0200 -> 0x8000) and 0x00008040 (link=#x0201)
                (tc-store 32 #x8000 #x00000201)
                (tc-store 32 #x8040 0)
                (setf (tricore-fcx cpu) #x00000200
                      (tricore-pcxi cpu) 0)))
    (declare (ignore steps))
    (check-eq "csa-exc" (tricore-exc cpu) +exc-syscall+)
    (check-eq "csa-d3-mul" (aref (tricore-d cpu) 3) 30000)
    (check-eq "csa-d4-madd" (aref (tricore-d cpu) 4) 60000)
    (check-eq "csa-d5-msub" (aref (tricore-d cpu) 5) 59100)
    (check-eq "csa-d0-divq" (aref (tricore-d cpu) 0) #xFFFFFFF2)
    (check-eq "csa-d1-divr" (aref (tricore-d cpu) 1) #xFFFFFFFE)
    (check-eq "csa-d2-retv" (aref (tricore-d cpu) 2) #xCAFE)
    (check-eq "csa-d8-restored" (aref (tricore-d cpu) 8) #x1111)
    (check-eq "csa-fcx-restored" (tricore-fcx cpu) #x00000200)
    (check-eq "csa-cpuid" (aref (tricore-d cpu) 10) #x00000162)
    (check-eq "csa-d11-loop" (aref (tricore-d cpu) 11) 50)))

(defun test-fpu-and-model-gating ()
  ;; TC1.3.1+ IEEE 754 FPU works; TC1.3 refuses FPU; TC1.31 refuses TC1.6 DIV and TC1.6.1 POPCNT.W
  (multiple-value-bind (cpu steps)
      (run-tc-prog 'tc131
        '((rlc.mov   :d 1 :const16 6)
          (rlc.mov   :d 2 :const16 7)
          (rlc.mov   :d 3 :const16 3)
          (rr.itof   :d 4 :s1 1)                            ; D4 = 6.0f
          (rr.itof   :d 5 :s1 2)                            ; D5 = 7.0f
          (rr.itof   :d 6 :s1 3)                            ; D6 = 3.0f
          (rrr.madd-f :d 7 :s3 6 :s1 4 :s2 5)               ; D7 = 6.0*7.0 + 3.0 = 45.0f
          (rrr.add-f :d 8 :s1 7 :s3 6)                      ; D8 = 45.0 + 3.0 = 48.0f
          (rr.div-f  :d 9 :s1 8 :s2 4)                      ; D9 = 48.0 / 6.0 = 8.0f
          (rr.ftoi   :d 10 :s1 9)                           ; D10 = 8
          (rr.cmp-f  :d 11 :s1 4 :s2 5)                     ; 6.0 < 7.0 -> 1
          (rr.cmp-f  :d 12 :s1 5 :s2 5)                     ; 7.0 == 7.0 -> 2
          (rc.syscall :const9 4)))
    (declare (ignore steps))
    (check-eq "fpu-exc" (tricore-exc cpu) +exc-syscall+)
    (check-eq "fpu-d7-45f" (aref (tricore-d cpu) 7) #x42340000)
    (check-eq "fpu-d10-8"  (aref (tricore-d cpu) 10) 8)
    (check-eq "fpu-d11-lt" (aref (tricore-d cpu) 11) 1)
    (check-eq "fpu-d12-eq" (aref (tricore-d cpu) 12) 2))

  ;; Model gating: TC1.3 does not have FPU (rr.itof raises :not-described -> stop=3)
  (multiple-value-bind (cpu steps)
      (run-tc-prog 'tc13 '((rr.itof :d 4 :s1 1)))
    (declare (ignore steps))
    (check-eq "tc13-no-fpu-exc"  (tricore-exc cpu) +exc-refused+)
    (check-eq "tc13-no-fpu-stop" (tricore-stop cpu) 3))

  ;; Model gating: TC1.3.1 does not have TC1.6 DIV
  (multiple-value-bind (cpu steps)
      (run-tc-prog 'tc131 '((rr.div :d 0 :s1 1 :s2 2)))
    (declare (ignore steps))
    (check-eq "tc131-no-div-exc" (tricore-exc cpu) +exc-refused+))

  ;; Model gating: TC1.6 does not have TC1.6.1 POPCNT.W, TC1.6.1 has it
  (multiple-value-bind (cpu steps)
      (run-tc-prog 'tc16 '((rr.popcnt-w :d 1 :s1 2)))
    (declare (ignore steps))
    (check-eq "tc16-no-popcnt-exc" (tricore-exc cpu) +exc-refused+))
  (multiple-value-bind (cpu steps)
      (run-tc-prog 'tc161
        '((rlc.mov-u :d 2 :const16 #x0F0F)
          (rr.popcnt-w :d 1 :s1 2)
          (rc.syscall :const9 5)))
    (declare (ignore steps))
    (check-eq "tc161-popcnt-d1" (aref (tricore-d cpu) 1) 8)))

(test-alu-and-flags)
(test-mem-and-atomics)
(test-mul-div-and-csa)
(test-fpu-and-model-gating)
(format t "tricore_sem: all 5 models (tc13..tc162) OK~%")
