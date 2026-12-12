;;;; sem.lisp - concrete execution semantics tests for Adapteva Epiphany.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.epiphany)

(defparameter *cpu* (make-epiphany))

(defun run-seq (bytes &optional (max-steps 48))
  (epiphany32-start *cpu* #x1000 #x4000)
  (ep-load-bytes #x1000 (append bytes (enc-idle)))
  (epiphany32-run *cpu* max-steps))

;; 1. 16-bit & 32-bit moves, movt, ALU, flags (Epiphany AC = NOT-borrow on sub)
(run-seq (append (enc-mov8 0 100)
                 (enc-mov16 20 #x5678)
                 (enc-movt 20 #x1234)              ; r20 = 0x12345678
                 (enc-addi16 1 0 -3)              ; r1 = 97
                 (enc-subi32 2 1 100)))           ; r2 = -3, AN=1, AC=0 (borrow)
(ep-check "movt-r20" (aref (ep-r *cpu*) 20) #x12345678)
(ep-check "addi16-r1" (aref (ep-r *cpu*) 1) 97)
(ep-check "subi32-r2" (aref (ep-r *cpu*) 2) (wrap 32 -3))
(ep-check "sub-an" (bit-at (ep-status *cpu*) 5) 1)
(ep-check "sub-ac-borrow" (bit-at (ep-status *cpu*) 6) 0)

;; 2. bitr, fext, fdep, lfsr
(run-seq (append (enc-mov16 0 #x0001)
                 (enc-bitr32 1 0)                 ; r1 = 0x80000000
                 (enc-mov16 2 #xABCD)
                 (enc-mov16 3 (logior (ash 3 5) 4)) ; pos=4, len=4
                 (enc-fext 4 2 3)                 ; r4 = 0xC
                 (enc-mov8 5 0)
                 (enc-fdep 5 4 3)                 ; r5 = 0xC0
                 (enc-mov16 6 #x0001)
                 (enc-mov16 7 #xB400)
                 (enc-lfsr 8 6 7)))               ; r8 = (1>>1)^0xB400 = 0xB400
(ep-check "bitr" (aref (ep-r *cpu*) 1) #x80000000)
(ep-check "fext" (aref (ep-r *cpu*) 4) #xC)
(ep-check "fdep" (aref (ep-r *cpu*) 5) #xC0)
(ep-check "lfsr" (aref (ep-r *cpu*) 8) #xB400)

;; 3. Memory loads/stores (byte/half/word/doubleword), post-modify & atomic testset
(mem-write 32 #x3000 0 :le)
(run-seq (append (enc-mov16 10 #x3000)
                 (enc-mov16 11 0)
                 (enc-mov16 12 #xBEEF)
                 (enc-testset32 2 0 12 10 11)     ; mem==0 -> writes 0xBEEF, r12 gets 0
                 (enc-mov16 13 #xDEAD)
                 (enc-testset32 2 0 13 10 11)     ; mem!=0 -> leaves 0xBEEF, r13 gets 0xBEEF
                 (enc-mov16 20 #x1111)
                 (enc-mov16 21 #x2222)
                 (enc-lsd32 3 1 1 0 20 10 1)      ; strd r20,[r10],+8 (post-mod)
                 (enc-lsd32 3 0 0 1 22 10 1)))    ; ldrd r22,[r10,-8]
(ep-check "testset-first" (aref (ep-r *cpu*) 12) 0)
(ep-check "testset-second" (aref (ep-r *cpu*) 13) #xBEEF)
(ep-check "strd-ldrd-lo" (aref (ep-r *cpu*) 22) #x1111)
(ep-check "strd-ldrd-hi" (aref (ep-r *cpu*) 23) #x2222)
(ep-check "postmod-r10" (aref (ep-r *cpu*) 10) #x3008)

;; 4. Special registers (movts/movfs across core/dma/mem/mesh) & gidis/gien/wand
(run-seq (append (enc-mov16 0 #x1234)
                 (enc-movts32 0 8 0)              ; iret = 0x1234
                 (enc-movfs32 0 1 8)              ; r1 = iret
                 (enc-movts32 1 2 0)              ; dma[2] = 0x1234
                 (enc-movfs32 1 2 2)              ; r2 = dma[2]
                 (enc-gidis)
                 (enc-wand)))
(ep-check "movts-movfs-iret" (aref (ep-r *cpu*) 1) #x1234)
(ep-check "movts-movfs-dma" (aref (ep-r *cpu*) 2) #x1234)
(ep-check "gidis-bit" (bit-at (ep-status *cpu*) 1) 1)
(ep-check "wand-bit" (bit-at (ep-status *cpu*) 3) 1)

;; 5. IEEE 754 FPU (float, fadd, fmul, fmadd, fsqrt, frecip, fabs, fix) AND IALU2 int32 mode!
(run-seq (append (enc-mov8 0 9)                   ; r0 = 9
                 (enc-fpu32 5 1 0 0)              ; float r1 = 9.0f
                 (enc-fext32 1 2 1)               ; fsqrt r2 = 3.0f
                 (enc-mov8 3 4)
                 (enc-fpu32 5 4 3 3)              ; float r4 = 4.0f
                 (enc-mov8 5 2)
                 (enc-fpu32 5 6 5 5)              ; float r6 = 2.0f
                 (enc-fpu32 3 6 2 4)              ; fmadd r6 = 2.0f + 3.0f*4.0f = 14.0f
                 (enc-fpu32 6 7 6 6)              ; fix r7 = 14
                 ;; Switch CONFIG.ARITHMODE = 4 (signed int32 mode) -> imul 7*6 = 42
                 (enc-mov16 20 0)
                 (enc-movt 20 #x0008)             ; bit 19 = 1 -> arithmode = 4
                 (enc-movts32 0 0 20)             ; config = 0x00080000
                 (enc-mov16 21 7)
                 (enc-mov16 22 6)
                 (enc-fpu32 2 23 21 22)))         ; imul r23 = 7 * 6 = 42
(ep-check "fpu-sqrt-fmadd-fix" (aref (ep-r *cpu*) 7) 14)
(ep-check "ialu2-imul" (aref (ep-r *cpu*) 23) 42)

;; 6. Conditional moves, branches & bl/jr subroutine
(let ((prog (ep-assemble
             '((mov8 0 0)
               (mov8 1 5)
               top
               (add16 0 0 1)
               (subi16 1 1 1)
               (bcc16 ne top)
               (bcc bl sub)
               (idle)
               sub
               (lsli 0 0 2)
               (addi16 0 0 1)
               (jr 14))
             #x1000)))
  (epiphany32-start *cpu* #x1000 #x4000)
  (ep-load-array #x1000 prog)
  (epiphany32-run *cpu* 64)
  (ep-check "loop-bl-jr" (aref (ep-r *cpu*) 0) 61))

(ep-report "epiphany_sem")
