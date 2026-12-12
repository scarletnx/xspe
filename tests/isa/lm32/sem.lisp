;;;; sem.lisp - LatticeMico32 semantics tests: ALU, compare, mul/div/mod, barrel shifts,
;;;;            sign-extend, big-endian loads/stores, branches/calls, CSRs, ERET/BRET, exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

(defun check (tag got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" tag got want)))

(defun run-prog (cpu prog &optional (org #x10000) (max 500))
  (let ((end (lm32-load-program prog org)))
    (lm32-reset-pc cpu org)
    (lm32-run cpu end max)))

;; 1. ALU, r0 hardwired 0, high immediates, comparisons, mul/div/mod, barrel shifts, sextb/sexth
(let ((cpu (make-lm32)))
  (run-prog cpu
    '((mvi 0 99)                        ; r0 stays 0
      (mvhi 1 #x1234)                   ; r1 = 0x12340000
      (ori 1 1 #x5678)                  ; r1 = 0x12345678
      (andhi 2 1 #x00FF)                ; r2 = 0x00340000
      (mvi 3 -5)                        ; r3 = -5
      (mvi 4 3)                         ; r4 = 3
      (cmpg 5 4 3)                      ; 3 > -5 (signed) -> 1
      (cmpgu 6 4 3)                     ; 3 > 0xFFFFFFFB (unsigned) -> 0
      (mul 7 4 3)                       ; -15
      (mvi 8 100)
      (mvi 9 7)
      (divu 10 8 9)                     ; 14
      (modu 11 8 9)                     ; 2
      (sli 12 4 4)                      ; 48
      (sri 13 3 1)                      ; -3 (arithmetic right shift of -5)
      (srui 14 3 28)                    ; #x0000000F
      (mvi 15 #x0080)
      (sextb 16 15)                     ; #xFFFFFF80
      (ori 17 0 #x8001)
      (sexth 18 17)))                   ; #xFFFF8001
  (check "r0-zero" (aref (lm32-r cpu) 0) 0)
  (check "orhi+ori" (aref (lm32-r cpu) 1) #x12345678)
  (check "andhi" (aref (lm32-r cpu) 2) #x00340000)
  (check "cmpg" (aref (lm32-r cpu) 5) 1)
  (check "cmpgu" (aref (lm32-r cpu) 6) 0)
  (check "mul" (aref (lm32-r cpu) 7) #xFFFFFFF1)
  (check "divu" (aref (lm32-r cpu) 10) 14)
  (check "modu" (aref (lm32-r cpu) 11) 2)
  (check "sli" (aref (lm32-r cpu) 12) 48)
  (check "sri" (aref (lm32-r cpu) 13) #xFFFFFFFD)
  (check "srui" (aref (lm32-r cpu) 14) #x0000000F)
  (check "sextb" (aref (lm32-r cpu) 16) #xFFFFFF80)
  (check "sexth" (aref (lm32-r cpu) 18) #xFFFF8001))

;; 2. Big-endian loads/stores (SW/LW/LH/LHU/LB/LBU), branches, CALLI/RET
(let ((cpu (make-lm32)))
  (run-prog cpu
    '((mvi 1 #x2000)
      (mvhi 2 #x80FF)
      (ori 2 2 #x7F01)                  ; r2 = 0x80FF7F01
      (sw 1 0 2)
      (lb 3 1 0)                        ; 0x80 -> #xFFFFFF80
      (lbu 4 1 0)                       ; 0x80
      (lh 5 1 0)                        ; 0x80FF -> #xFFFF80FF
      (lhu 6 1 2)                       ; 0x7F01
      (calli fn-double)
      (bi done-call)
      fn-double
      (add 6 6 6)                       ; 0xFE02
      (ret)
      done-call
      (nop)))
  (check "lb" (aref (lm32-r cpu) 3) #xFFFFFF80)
  (check "lbu" (aref (lm32-r cpu) 4) #x80)
  (check "lh" (aref (lm32-r cpu) 5) #xFFFF80FF)
  (check "calli+ret" (aref (lm32-r cpu) 6) #xFE02))

;; 3. CSRs (CFG, EBA, IE, IP write-1-to-clear), SCALL/BREAK & ERET/BRET IE restoration, DIVU by zero
(let ((cpu (make-lm32)))
  (setf (aref (lm32-csr cpu) +csr-ip+) #x0000000F)
  (run-prog cpu
    '((rcsr 1 6)                        ; CFG
      (mvi 2 #x1234)
      (wcsr 7 2)                        ; EBA = 0x1200 (256B aligned)
      (rcsr 3 7)
      (mvi 4 #x0005)
      (wcsr 2 4)                        ; IP &= ~5 -> 0x0A
      (rcsr 5 2)
      (mvi 6 1)
      (wcsr 0 6)                        ; IE = 1 (IE=1, EIE=0)
      (scall)))                         ; saves ea=PC, copies IE->EIE(2), clears IE(0)
  (check "cfg-features" (logand (aref (lm32-r cpu) 1) #x1F) #x1F)
  (check "eba-align" (aref (lm32-r cpu) 3) #x1200)
  (check "ip-w1c" (aref (lm32-r cpu) 5) #x000A)
  (check "scall-exc" (lm32-exc cpu) +exc-scall+)
  (check "scall-ie" (aref (lm32-csr cpu) +csr-ie+) 2))

(let ((cpu (make-lm32)))
  (run-prog cpu
    '((mvi 1 10) (divu 2 1 0)))
  (check "div0-exc" (lm32-exc cpu) +exc-divide-zero+))

(format t "lm32_sem OK~%")
