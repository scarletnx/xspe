;; Espresso scalar FP, paired-single, and MTFSF semantics on edge and normal operands.

(in-package :isa.ppc)

(defvar *esp-fp-fails* 0)

(defun check-eq (label got want)
  (unless (= got want)
    (format t "FAIL ~A: got #x~X, want #x~X~%" label got want)
    (incf *esp-fp-fails*)))

(defun run-esp (program &optional init)
  (run-prog program
            (lambda (cpu)
              (setf (ppu-msr cpu) #x0000B000
                    (ppu-hid2 cpu) #xE0000000)
              (when init (funcall init cpu)))))

;; 1. MTFSF / MTFSF. across nibble masks and FEX/VX summaries
(let ((cpu (run-esp '((mtfsf #x01 1))
                    (lambda (cpu) (setf (aref (ppu-fpr cpu) 1) #x12345673)))))
  (check-eq "mtfsf #x01" (ppu-fpscr cpu) #x00000003))

(let ((cpu (run-esp '((mtfsf #x05 1))
                    (lambda (cpu)
                      (setf (ppu-fpscr cpu) #x00000222
                            (aref (ppu-fpr cpu) 1) #xABCD0003)))))
  (check-eq "mtfsf #x05 partial mask" (ppu-fpscr cpu) #x00000023))

(let ((cpu (run-esp '((mtfsf. #xFF 1))
                    (lambda (cpu) (setf (aref (ppu-fpr cpu) 1) #x01000080)))))
  (check-eq "mtfsf. #xFF summary" (ppu-fpscr cpu) #x61000080)
  (check-eq "mtfsf. cr1" (ldb (byte 4 24) (ppu-cr cpu)) #x6))

(let ((cpu (run-esp '((mtfsf #x00 1))
                    (lambda (cpu)
                      (setf (ppu-fpscr cpu) #x00000003
                            (aref (ppu-fpr cpu) 1) #xFFFFFFFF)))))
  (check-eq "mtfsf #x00 noop" (ppu-fpscr cpu) #x00000003))

;; 2. Scalar FP: arithmetic, FMA, frsp, fctiw, NaN/Inf/-0
(let ((cpu (run-esp '((fadd 4 1 2)
                      (fadds 5 1 2)
                      (fmadd 6 1 3 2)
                      (fnmadds 7 1 3 2)
                      (fdivs 8 1 2)
                      (frsp 9 10)
                      (fctiw 11 12))
                    (lambda (cpu)
                      (setf (aref (ppu-fpr cpu) 1) #x3FF8000000000000 ; 1.5
                            (aref (ppu-fpr cpu) 2) #x4000000000000000 ; 2.0
                            (aref (ppu-fpr cpu) 3) #x4004000000000000 ; 2.5
                            (aref (ppu-fpr cpu) 10) #x3FF0000030000000 ; 1 + 2^-23 + 2^-24
                            (aref (ppu-fpr cpu) 12) #x400C000000000000))))) ; 3.5 -> RNE 4
  (check-eq "fadd 1.5+2" (aref (ppu-fpr cpu) 4) #x400C000000000000)
  (check-eq "fadds 1.5+2" (aref (ppu-fpr cpu) 5) #x400C000000000000)
  (check-eq "fmadd 1.5*2.5+2=5.75" (aref (ppu-fpr cpu) 6) #x4017000000000000)
  (check-eq "fnmadds -(1.5*2.5+2)=-5.75" (aref (ppu-fpr cpu) 7) #xC017000000000000)
  (check-eq "fdivs 1.5/2=0.75" (aref (ppu-fpr cpu) 8) #x3FE8000000000000)
  (check-eq "frsp tie->even" (aref (ppu-fpr cpu) 9) #x3FF0000040000000)
  (check-eq "fctiw 3.5" (logand (aref (ppu-fpr cpu) 11) #xFFFFFFFF) 4))

;; Edge cases: 1 / -0 -> -Inf, +Inf * -0 -> default QNaN, (-0) + (-0) -> -0
(let ((cpu (run-esp '((fdiv 4 1 2)
                      (fmul 5 3 2)
                      (fadd 6 2 2))
                    (lambda (cpu)
                      (setf (aref (ppu-fpr cpu) 1) #x3FF0000000000000
                            (aref (ppu-fpr cpu) 2) #x8000000000000000
                            (aref (ppu-fpr cpu) 3) #x7FF0000000000000)))))
  (check-eq "fdiv 1/-0" (aref (ppu-fpr cpu) 4) #xFFF0000000000000)
  (check-eq "fmul inf*-0" (aref (ppu-fpr cpu) 5) #x7FF8000000000000)
  (check-eq "fadd -0+-0" (aref (ppu-fpr cpu) 6) #x8000000000000000))

;; 3. Paired singles: ps_add, ps_sub, ps_mul, ps_muls0/1, ps_div, ps_madd/msub/nmadd/nmsub, ps_sum0/1
(let ((cpu (run-esp '((ps_add 4 1 2)
                      (ps_sub 5 1 2)
                      (ps_muls0 6 1 2)
                      (ps_muls1 7 1 2)
                      (ps_madd 8 1 3 2)
                      (ps_nmadd 9 1 3 2)
                      (ps_sum0 10 1 3 2)
                      (ps_sum1 11 1 3 2))
                    (lambda (cpu)
                      (setf (aref (ppu-fpr cpu) 1) #x3FF8000000000000 ; f1 = (1.5, 2.0)
                            (aref (ppu-ps1 cpu) 1) #x4000000000000000
                            (aref (ppu-fpr cpu) 2) #x4000000000000000 ; f2 = (2.0, 3.0)
                            (aref (ppu-ps1 cpu) 2) #x4008000000000000
                            (aref (ppu-fpr cpu) 3) #x3FF0000000000000 ; f3 = (1.0, 4.0)
                            (aref (ppu-ps1 cpu) 3) #x4010000000000000)))))
  (check-eq "ps_add ps0" (aref (ppu-fpr cpu) 4) #x400C000000000000) ; 3.5
  (check-eq "ps_add ps1" (aref (ppu-ps1 cpu) 4) #x4014000000000000) ; 5.0
  (check-eq "ps_sub ps0" (aref (ppu-fpr cpu) 5) #xBFE0000000000000) ; -0.5
  (check-eq "ps_sub ps1" (aref (ppu-ps1 cpu) 5) #xBFF0000000000000) ; -1.0
  (check-eq "ps_muls0 ps0" (aref (ppu-fpr cpu) 6) #x4008000000000000) ; 1.5*2 = 3.0
  (check-eq "ps_muls0 ps1" (aref (ppu-ps1 cpu) 6) #x4010000000000000) ; 2.0*2 = 4.0
  (check-eq "ps_muls1 ps0" (aref (ppu-fpr cpu) 7) #x4012000000000000) ; 1.5*3 = 4.5
  (check-eq "ps_muls1 ps1" (aref (ppu-ps1 cpu) 7) #x4018000000000000) ; 2.0*3 = 6.0
  (check-eq "ps_madd ps0" (aref (ppu-fpr cpu) 8) #x400C000000000000) ; 1.5*1+2 = 3.5
  (check-eq "ps_madd ps1" (aref (ppu-ps1 cpu) 8) #x4026000000000000) ; 2*4+3 = 11.0
  (check-eq "ps_nmadd ps0" (aref (ppu-fpr cpu) 9) #xC00C000000000000) ; -3.5
  (check-eq "ps_nmadd ps1" (aref (ppu-ps1 cpu) 9) #xC026000000000000) ; -11.0
  ;; ps_sum0 FRT, FRA, FRC, FRB: ps0 = FRA.ps0 + FRB.ps1 = 1.5 + 3.0 = 4.5, ps1 = FRC.ps1 = 4.0
  (check-eq "ps_sum0 ps0" (aref (ppu-fpr cpu) 10) #x4012000000000000)
  (check-eq "ps_sum0 ps1" (aref (ppu-ps1 cpu) 10) #x4010000000000000)
  ;; ps_sum1 FRT, FRA, FRC, FRB: ps0 = FRC.ps0 = 1.0, ps1 = FRA.ps0 + FRB.ps1 = 1.5 + 3.0 = 4.5
  (check-eq "ps_sum1 ps0" (aref (ppu-fpr cpu) 11) #x3FF0000000000000)
  (check-eq "ps_sum1 ps1" (aref (ppu-ps1 cpu) 11) #x4012000000000000))

(if (= *esp-fp-fails* 0)
    (format t "ppu_espresso_fp: PASS~%")
    (error "ppu_espresso_fp: FAIL (~D failures)" *esp-fp-fails*))
