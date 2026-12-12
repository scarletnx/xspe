;;;; sem.lisp - Sunplus S+core 7 semantic tests (ALU, flags, DSP MAC, PCE parallel, LL/SC, unaligned, TLB).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(defun score-expect (label got want)
  (unless (eql got want)
    (error "score_sem ~A: got ~S (#x~X), want ~S (#x~X)" label got got want want)))

(defun run-snippet (cpu prog)
  (let ((end (score-load-program prog #x1000)))
    (setf (score-pc cpu) #x1000 (score-exc cpu) 0 (score-halted cpu) 0)
    (score-run cpu end 200)))

(defun run-sem-tests ()
  (let ((cpu (make-score)) (checks 0))
    (flet ((chk (lbl g w) (score-expect lbl g w) (setq checks (+ checks 1))))
      ;; 1. 32-bit ALU, flags, conditional moves, addei!/subei! (2^imm4)
      (run-snippet cpu '((ldi 4 100)
                         (ldi 5 30)
                         (add 6 4 5)
                         (sub-c 7 4 5)
                         (mvgt 8 6)
                         (addei16 4 4)      ; 100 + 2^4 = 116
                         (subei16 4 2)))    ; 116 - 2^2 = 112
      (chk "add" (score-r-read cpu 6) 130)
      (chk "sub" (score-r-read cpu 7) 70)
      (chk "mvgt" (score-r-read cpu 8) 130)
      (chk "addei-subei" (score-r-read cpu 4) 112)

      ;; 2. Saturating DSP ops, CLZ, BITREV
      (run-snippet cpu '((ldis 4 #x7FFF)
                         (ori 4 #xFFFF)
                         (ldi 5 10)
                         (add-s 6 4 5)      ; saturates to 0x7FFFFFFF
                         (ldis 7 #x8000)
                         (abs-s 8 7)        ; saturates to 0x7FFFFFFF
                         (ldi 9 #x00F0)
                         (clz 10 9)         ; 24 leading zeros
                         (ldi 11 8)
                         (bitrev 12 9 11))) ; reverse low 8 bits of 0xF0 -> 0x0F
      (chk "add.s" (score-r-read cpu 6) #x7FFFFFFF)
      (chk "abs.s" (score-r-read cpu 8) #x7FFFFFFF)
      (chk "clz" (score-r-read cpu 10) 24)
      (chk "bitrev" (score-r-read cpu 12) #x0F)

      ;; 3. Multiply, DSP MAC (mad/msb/madl), Divide, MFCE/MTCE
      (run-snippet cpu '((ldi 4 12)
                         (ldi 5 9)
                         (mul 4 5)          ; CE = 108
                         (ldi 6 5)
                         (ldi 7 4)
                         (mad 6 7)          ; CE = 108 + 20 = 128
                         (mfce 8 0 1)       ; er=1 -> CEL = 128
                         (ldi 9 100)
                         (ldi 10 7)
                         (div 9 10)         ; CEL = 14, CEH = 2
                         (mfce 11 12 3)))   ; er=3 -> r11=CEH(2), r12=CEL(14)
      (chk "mad-cel" (score-r-read cpu 8) 128)
      (chk "div-rem" (score-r-read cpu 11) 2)
      (chk "div-quot" (score-r-read cpu 12) 14)

      ;; 4. Score7 PCE 16+16 parallel register swap: mv! r4, r5 || mv! r5, r4
      (run-snippet cpu '((ldi 4 #x1234)
                         (ldi 5 #x5678)
                         (pce (mv16 4 5) (mv16 5 4))))
      (chk "pce-r4" (score-r-read cpu 4) #x5678)
      (chk "pce-r5" (score-r-read cpu 5) #x1234)

      ;; 5. Hardware loop counter SR0 (CNT) with bcnz
      (run-snippet cpu '((ldi 4 5)
                         (mtsr 4 0)         ; SR0 (CNT) = 5
                         (ldi 5 0)
                         (ldi 6 1)
                         loop
                         (add 5 5 6)
                         (bcnz loop)))      ; runs 5 + 1 = 6 iterations (branches 5 times while CNT!=0)
      (chk "bcnz-sum" (score-r-read cpu 5) 6)
      (chk "bcnz-cnt" (aref (score-sr cpu) 0) 0)

      ;; 6. Atomic LL/SC (alw / asw), BP-relative lwp!/swp!, push!/pop!
      (with-isa (score32) (set-mem 32 #x2000 42))
      (run-snippet cpu '((ldi 2 #x2000)      ; BP = r2 = 0x2000
                         (alw 4 2)          ; r4 = 42, reserve 0x2000
                         (ldi 5 99)
                         (asw 5 2)          ; succeeds: mem[0x2000]=99, r5=1
                         (lwp16 6 0)        ; load [r2+0] -> 99
                         (nop16)            ; align next 32-bit ldi to 4 bytes
                         (ldi 0 #x2200)
                         (ldi 18 #xABCD)    ; high reg r18
                         (push16 18 0)      ; push high reg r18 via [r0]
                         (pop16 19 0)))     ; pop into high reg r19
      (chk "alw" (score-r-read cpu 4) 42)
      (chk "asw-ok" (score-r-read cpu 5) 1)
      (chk "lwp16" (score-r-read cpu 6) 99)
      (chk "push-pop-hi" (score-r-read cpu 19) #xFFFFABCD)

      ;; 7. Unaligned streaming load (lcb/lcw/lce) from offset +1
      (with-isa (score32)
        (set-mem 32 #x2100 #x44332211)
        (set-mem 32 #x2104 #x88776655))
      (run-snippet cpu '((ldi 4 #x2101)
                         (lcb 4)
                         (lcw 5 4)))        ; bytes at 2101..2104 = 22 33 44 55 -> #x55443322
      (chk "lcw-unaligned" (score-r-read cpu 5) #x55443322)

      ;; 8. Software TLB search (mtptlb / stlb / mftlb)
      (run-snippet cpu '((ldis 4 #x1234)
                         (ori 4 #x5007)
                         (ldi 5 3)
                         (mtcr 5 8)         ; TLBPT (CR8) = 3
                         (mtcr 4 11)        ; PEVN (CR11) = 0x12345007
                         (mtptlb)
                         (mtcr 4 9)         ; PEADDR (CR9) = 0x12345007
                         (ldi 6 0)
                         (mtcr 6 8)
                         (stlb)             ; finds index 3 -> CR8
                         (mfcr 7 8)
                         (mtcr 6 11)
                         (mftlb)
                         (mfcr 8 11)))
      (chk "stlb-idx" (score-r-read cpu 7) 3)
      (chk "mftlb-val" (score-r-read cpu 8) #x12345007)

      (format t "score_sem checks ~D ok~%" checks))))

(run-sem-tests)
