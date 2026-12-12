;;;; sem.lisp - TI MSP430 / MSP430X semantics tests: constant generators, addressing modes,
;;;;            ALU/BCD DADD, Format II, jumps, extension words, MOVA/ADDA/SUBA/CMPA/CALLA/PUSHM/POPM/RR*M.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.msp430)

(defun check (tag got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" tag got want)))

(defun run-prog (cpu prog &optional (org #x1000) (max 500))
  (let ((end (msp430-load-program prog org)))
    (msp430-reset-pc cpu org)
    (msp430-run cpu end max)))

;; 1. Constant generators (#0, #1, #2, #4, #8, #-1), ALU, flags, SWPB, SXT, RRA, RRC
(let ((cpu (make-msp430)))
  (run-prog cpu
    '((mov 3 0 0 0 4)                   ; R4 = #0 (CG2 As=0)
      (add 3 0 0 1 4)                   ; R4 += #1 -> 1
      (add 3 0 0 2 4)                   ; R4 += #2 -> 3
      (add 2 0 0 2 4)                   ; R4 += #4 -> 7
      (add 2 0 0 3 4)                   ; R4 += #8 -> 15
      (mov 3 0 0 3 5)                   ; R5 = #-1 -> #xFFFF
      (mov 0 0 0 3 6) #x1234            ; R6 = #x1234
      (swpb 0 6)                        ; R6 = #x3412
      (mov 0 0 0 3 7) #x0085            ; R7 = #x0085
      (sxt 0 7)                         ; R7 = #xFF85 (sign-extended byte!)
      (rra 0 0 7)                       ; R7 = #xFFC2, C=1
      (mov 0 0 0 3 8) #x0002
      (rrc 0 0 8)))                     ; R8 = #x8001 (rotated C=1 into bit 15!)
  (check "cg-sum" (msp430-rget cpu 4) 15)
  (check "cg-neg1" (msp430-rget cpu 5) #xFFFF)
  (check "swpb" (msp430-rget cpu 6) #x3412)
  (check "sxt+rra" (msp430-rget cpu 7) #xFFC2)
  (check "rrc" (msp430-rget cpu 8) #x8001))

;; 2. Packed BCD DADD (16-bit: 0x1999 + 0x0001 = 0x2000; 0x9999 + 0x0001 = 0x0000 with C=1)
(let ((cpu (make-msp430)))
  (run-prog cpu
    '((mov 0 0 0 3 4) #x1999
      (bic 3 0 0 1 2)                   ; clear C (BIC #1, SR)
      (dadd 3 0 0 1 4)                  ; 0x1999 + 1 (BCD) = 0x2000, C=0
      (mov 0 0 0 3 5) #x9999
      (dadd 3 0 0 1 5)))                ; 0x9999 + 1 (BCD) = 0x0000, C=1, Z=1
  (check "dadd-2000" (msp430-rget cpu 4) #x2000)
  (check "dadd-wrap" (msp430-rget cpu 5) #x0000)
  (check "dadd-cz" (logand (msp430-sr cpu) 3) 3))

;; 3. MSP430X 20-bit MOVA/ADDA/SUBA/CMPA, extension-word repeat (3x ADD), multi-bit rotates
(let ((cpu (make-msp430)))
  (run-prog cpu
    '((mova-imm #x3 4) #x4560           ; R4 = #x34560 (20-bit!)
      (adda-imm #x1 4) #x000A           ; R4 = #x4456A
      (suba-imm #x0 4) #x006A           ; R4 = #x44500
      (mova-r-abs 4 #x0) #x2000         ; mem20[0x2000] = #x44500
      (mova-abs-r #x0 5) #x2000         ; R5 = #x44500
      ;; Extension word repeat: repeat ADD #1, R6 4 times (dsxt=3 -> 4 reps!)
      (mov 3 0 0 0 6)                   ; R6 = 0
      (ext 0 0 1 3)                     ; al=1 (word), rep=4
      (add 3 0 0 1 6)                   ; R6 = 4
      ;; Multi-bit rotates: RLAM.A #3, R7 (0x10000 << 3 = 0x80000), RRUM.A #2, R7 (= 0x20000)
      (mova-imm #x1 7) #x0000
      (rlam 2 0 7)                      ; shift left 3 -> #x80000
      (rrum 1 0 7)))                    ; shift right unsigned 2 -> #x20000
  (check "mova+adda+suba" (msp430-rget cpu 4) #x44500)
  (check "mova-mem20" (msp430-rget cpu 5) #x44500)
  (check "ext-repeat" (msp430-rget cpu 6) 4)
  (check "rlam+rrum" (msp430-rget cpu 7) #x20000))

;; 4. MSP430X CALLA #imm20 + PUSHM.A + POPM.A + RETA (MOVA @SP+, PC) + RETI 20-bit
(let ((cpu (make-msp430)))
  (run-prog cpu
    '((mov 0 0 0 3 1) #x3000            ; SP = 0x3000
      (mova-imm #x1 8) #x1111           ; R8 = 0x11111
      (mova-imm #x2 9) #x2222           ; R9 = 0x22222
      (mova-imm #x3 10) #x3333          ; R10 = 0x33333
      (calla-imm 0) (word sub20)
      (jmp done20)
      sub20
      (pushm 0 2 10)                    ; pushm.a #3, R10 (pushes R10, R9, R8)
      (mov 3 0 0 0 8)
      (mov 3 0 0 0 9)
      (mov 3 0 0 0 10)
      (popm 0 2 10)                     ; popm.a #3, R10 (restores R8, R9, R10)
      (adda-imm 0 8) #x0001             ; R8 = 0x11112
      (mova-inc 1 0)                    ; RETA = MOVA @SP+, PC
      done20
      (nop)))
  (check "calla+pushm+popm-r8" (msp430-rget cpu 8) #x11112)
  (check "calla+pushm+popm-r9" (msp430-rget cpu 9) #x22222)
  (check "calla+pushm+popm-r10" (msp430-rget cpu 10) #x33333)
  (check "sp-balanced" (msp430-rget cpu 1) #x3000))

(format t "msp430_sem OK~%")
