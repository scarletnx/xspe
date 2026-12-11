;;;; fpp.lisp - unit tests for PDP-11 FIS (KEV11) and FP11 instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pdp11)

(defvar *fp-checks* 0)
(defvar *fp-wrong* 0)

(defun fp-check (label got want)
  (incf *fp-checks*)
  (unless (equal got want)
    (incf *fp-wrong*)
    (format t "FAIL ~A: got ~S want ~S~%" label got want)))

(defun run-pdp (model prog &key (steps 100) (setup nil))
  (let* ((words (pdp11-assemble model prog #o1000))
         (cpu (make-pdp11))
         (start-fn (symbol-function (pdp11-sym model 'start)))
         (run-fn (symbol-function (pdp11-sym model 'run))))
    (loop for i from 0 for w in words do (mem-write 16 (+ #o1000 (* 2 i)) w :le))
    (funcall start-fn cpu #o1000 #o4000)
    (when setup (funcall setup cpu))
    (funcall run-fn cpu steps)
    cpu))

;; ---- FIS on :lsi11kev (FADD, FSUB, FMUL, FDIV) --------------------------------------
;; DEC F-float words: 1.5 = #x40C0/#x0000, 2.0 = #x4100/#x0000, 3.5 = #x4160/#x0000,
;; 3.0 = #x4140/#x0000, 0.75 = #x4040/#x0000, -0.5 = #xC000/#x0000

(flet ((fis-op (op a0 a1 b0 b1)
         (run-pdp :lsi11kev `((,op r0) (halt))
                  :setup (lambda (cpu)
                           (setf (aref (pdp11-r cpu) 0) #o2000)
                           (mem-write 16 #o2000 b0 :le) (mem-write 16 #o2002 b1 :le)
                           (mem-write 16 #o2004 a0 :le) (mem-write 16 #o2006 a1 :le)))))
  (let ((c (fis-op 'fadd #x40C0 0 #x4100 0))) ; 1.5 + 2.0 = 3.5 (#x4160)
    (fp-check "fis fadd r0" (aref (pdp11-r c) 0) #o2004)
    (fp-check "fis fadd res" (mem-read 16 #o2004 :le) #x4160)
    (fp-check "fis fadd psw cc" (logand (pdp11-psw c) #o17) 0))
  (let ((c (fis-op 'fsub #x40C0 0 #x4100 0))) ; 1.5 - 2.0 = -0.5 (#xC000)
    (fp-check "fis fsub res" (mem-read 16 #o2004 :le) #xC000)
    (fp-check "fis fsub N=1" (logand (pdp11-psw c) #o17) #o10))
  (let ((c (fis-op 'fmul #x40C0 0 #x4100 0))) ; 1.5 * 2.0 = 3.0 (#x4140)
    (fp-check "fis fmul res" (mem-read 16 #o2004 :le) #x4140))
  (let ((c (fis-op 'fdiv #x40C0 0 #x4100 0))) ; 1.5 / 2.0 = 0.75 (#x4040)
    (fp-check "fis fdiv res" (mem-read 16 #o2004 :le) #x4040)))

;; LSI-11 Appendix B item 22: FMUL and FDIV write one scratch word at (R6)-2
;; while keeping R6 unchanged; FADD and FSUB leave (R6)-2 untouched.
(flet ((fis-r6-probe (op)
         (run-pdp :lsi11kev `((,op r0) (halt))
                  :setup (lambda (cpu)
                           (setf (aref (pdp11-r cpu) 0) #o2000)
                           (mem-write 16 #o2000 #x4100 :le) (mem-write 16 #o2002 0 :le)
                           (mem-write 16 #o2004 #x40C0 :le) (mem-write 16 #o2006 0 :le)
                           (mem-write 16 #o3776 #xBEEF :le)))))
  (let ((c (fis-r6-probe 'fadd)))
    (fp-check "fis fadd keeps (R6)-2" (mem-read 16 #o3776 :le) #xBEEF)
    (fp-check "fis fadd keeps R6" (aref (pdp11-r c) 6) #o4000))
  (let ((c (fis-r6-probe 'fsub)))
    (fp-check "fis fsub keeps (R6)-2" (mem-read 16 #o3776 :le) #xBEEF))
  (let ((c (fis-r6-probe 'fmul)))
    (fp-check "fis fmul clobbers (R6)-2" (not (= (mem-read 16 #o3776 :le) #xBEEF)) t)
    (fp-check "fis fmul keeps R6" (aref (pdp11-r c) 6) #o4000))
  (let ((c (fis-r6-probe 'fdiv)))
    (fp-check "fis fdiv clobbers (R6)-2" (not (= (mem-read 16 #o3776 :le) #xBEEF)) t)
    (fp-check "fis fdiv keeps R6" (aref (pdp11-r c) 6) #o4000)))

;; ---- FP11 on :j11 -------------------------------------------------------------------

;; Control + F-mode arithmetic: LDF, ADDF, SUBF, MULF, DIVF, NEGF, ABSF, CMPF, CFCC, STF, CLRF, TSTF
(let ((c (run-pdp :j11
                  '((setf) (seti)
                    (ldf 0 (imm #x40C0))       ; AC0 = 1.5
                    (addf 0 (imm #x4100))      ; AC0 = 3.5 (#x4160)
                    (mulf 0 (imm #x4100))      ; AC0 = 7.0 (#x41E0)
                    (subf 0 (imm #x4080))      ; AC0 = 6.0 (#x41C0)
                    (divf 0 (imm #x4100))      ; AC0 = 3.0 (#x4140)
                    (negf 0)                   ; AC0 = -3.0 (#xC140)
                    (stf 0 (abs #o2100))       ; mem[#o2100] = -3.0
                    (absf 0)                   ; AC0 = +3.0 (#x4140)
                    (cmpf 0 (imm #x4100))      ; compare 2.0 against AC0 (3.0): 2.0 < 3.0 -> FN=1
                    (cfcc)
                    (stfps r1)
                    (clrf 1)
                    (tstf 1)
                    (halt)))))
  (fp-check "fp11 arith AC0" (aref (pdp11-ac c) 0) #x4140)
  (fp-check "fp11 stf -3.0" (mem-read 16 #o2100 :le) #xC140)
  (fp-check "fp11 cmpf+cfcc N=1" (logand (pdp11-psw c) #o17) #o10)
  (fp-check "fp11 stfps FN=1" (logand (aref (pdp11-r c) 1) #o17) #o10)
  (fp-check "fp11 clrf+tstf FZ=1" (logand (pdp11-fps c) #o17) #o4))

;; MODF: 3.25 * 1.0 -> AC1 (int) = 3.0 (#x4140), AC0 (frac) = 0.25 (#x3F80)
(let ((c (run-pdp :j11
                  '((setf)
                    (ldf 0 (imm #x4150))       ; AC0 = 3.25
                    (modf 0 (imm #x4080))      ; * 1.0 -> AC1=3.0, AC0=0.25
                    (halt)))))
  (fp-check "fp11 modf int (AC1)" (aref (pdp11-ac c) 1) #x4140)
  (fp-check "fp11 modf frac (AC0)" (aref (pdp11-ac c) 0) #x3F80))

;; STEXP / LDEXP / LDCIF / STCFI (both 16-bit and 32-bit long)
(let ((c (run-pdp :j11
                  '((setf) (seti)
                    (ldcif 0 (imm #o177766))   ; AC0 = -10.0 (-0.625 * 2^4 -> e=132=#x84, #xC220)
                    (stexp 0 r2)               ; R2 = 4
                    (ldexp 0 (imm 5))          ; AC0 = -20.0
                    (stcfi 0 r3)               ; R3 = -20 (#o177754)
                    (setl)
                    (ldcif 2 (abs #o2200))     ; AC2 = 100000.0 (32-bit long)
                    (stcfi 2 (abs #o2204))     ; store back as 32-bit long
                    (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           ;; 100000 = #x000186A0 (MSW first)
                           (mem-write 16 #o2200 #x0001 :le)
                           (mem-write 16 #o2202 #x86A0 :le)))))
  (fp-check "fp11 stexp(-10)" (aref (pdp11-r c) 2) 4)
  (fp-check "fp11 ldexp+stcfi(-20)" (aref (pdp11-r c) 3) #o177754)
  (fp-check "fp11 ldclf+stcfl hi" (mem-read 16 #o2204 :le) #x0001)
  (fp-check "fp11 ldclf+stcfl lo" (mem-read 16 #o2206 :le) #x86A0))

;; D-mode + LDCFF / STCFF + LDFPS + divide-by-zero trap (vector 244) + STST
(let ((c (run-pdp :j11
                  '((setf)
                    (ldf 0 (imm #x40C0))       ; AC0 = 1.5 (F)
                    (stcff 0 (abs #o2300))     ; STCFD -> D-float at #o2300
                    (setd)
                    (ldf 1 (abs #o2300))       ; AC1 = 1.5 (D)
                    (addf 1 (imm #x4100))      ; AC1 = 3.5 (D)
                    (setf)
                    (ldcff 2 (abs #o2300))     ; LDCDF -> 1.5 (F) in AC2
                    (divf 0 (imm 0))           ; divide by zero -> trap 244 (FEC=4)
                    (halt))
                  :setup (lambda (cpu)
                           (declare (ignore cpu))
                           ;; vector 244 -> handler at #o3000: STST #o2400; HALT
                           (mem-write 16 #o244 #o3000 :le)
                           (mem-write 16 #o246 #o340 :le)
                           (let ((h (pdp11-assemble :j11 '((stst (abs #o2400)) (halt)) #o3000)))
                             (loop for i from 0 for w in h do (mem-write 16 (+ #o3000 (* 2 i)) w :le)))))))
  (fp-check "fp11 stcfd+addd AC1" (aref (pdp11-ac c) 1) #x4160)
  (fp-check "fp11 ldcdf AC2" (aref (pdp11-ac c) 2) #x40C0)
  (fp-check "fp11 div0 FEC=4" (mem-read 16 #o2400 :le) 4)
  (fp-check "fp11 div0 FER=1" (ldb (byte 1 15) (pdp11-fps c)) 1))

(format t "pdp11_fpp: ~D checks, ~D wrong~%" *fp-checks* *fp-wrong*)
(unless (= *fp-wrong* 0) (error "pdp11_fpp: ~D wrong" *fp-wrong*))
