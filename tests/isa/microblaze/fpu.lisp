;;;; fpu.lisp - MicroBlaze single-precision IEEE 754 FPU semantics tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.microblaze)

(let ((ok t) (checked 0))
  (flet ((check (label got want)
           (incf checked)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got #x~X want #x~X~%" label got want)))
         (run-prog (prog &key (org #x2000) (max 100) setup)
           (let ((cpu (make-microblaze)))
             (when setup (funcall setup cpu))
             (let ((end (mb-load-program prog org)))
               (mb-reset-pc cpu org)
               (mb-run cpu end max)
               cpu))))

    ;; 1. Arithmetic (fadd, frsub = rB-rA, fmul, fdiv = rB/rA, fsqrt) and flt/fint.
    (let ((c (run-prog '((addik 1 0 3)               ; 3
                         (addik 2 0 12)              ; 12
                         (flt 3 1)                   ; r3 = 3.0f (#x40400000)
                         (flt 4 2)                   ; r4 = 12.0f (#x41400000)
                         (fadd 5 3 4)                ; 15.0f (#x41700000)
                         (frsub 6 3 4)               ; r4 - r3 = 12.0 - 3.0 = 9.0f (#x41100000)
                         (fmul 7 3 4)                ; 36.0f (#x42100000)
                         (fdiv 8 3 4)                ; r4 / r3 = 12.0 / 3.0 = 4.0f (#x40800000)
                         (fsqrt 9 6)                 ; sqrt(9.0) = 3.0f (#x40400000)
                         (fint 10 5)                 ; 15
                         (addik 11 0 -7)
                         (flt 12 11)                 ; -7.0f (#xC0E00000)
                         (fint 13 12)))))            ; -7 (#xFFFFFFF9)
      (check "flt-3" (aref (mb-r c) 3) #x40400000)
      (check "flt-12" (aref (mb-r c) 4) #x41400000)
      (check "fadd" (aref (mb-r c) 5) #x41700000)
      (check "frsub-rb-ra" (aref (mb-r c) 6) #x41100000)
      (check "fmul" (aref (mb-r c) 7) #x42100000)
      (check "fdiv-rb-ra" (aref (mb-r c) 8) #x40800000)
      (check "fsqrt" (aref (mb-r c) 9) #x40400000)
      (check "fint-15" (aref (mb-r c) 10) 15)
      (check "flt-neg" (aref (mb-r c) 12) #xC0E00000)
      (check "fint-neg" (aref (mb-r c) 13) #xFFFFFFF9))

    ;; 2. All 7 comparisons (rB <op> rA): r1=3.0, r2=12.0, r3=12.0, r4=qNaN.
    (let ((c (run-prog '((fcmp.lt 10 2 1)            ; r1(3) < r2(12) -> 1
                         (fcmp.lt 11 1 2)            ; r2(12) < r1(3) -> 0
                         (fcmp.le 12 2 1)            ; 3 <= 12 -> 1
                         (fcmp.le 13 2 3)            ; 12 <= 12 -> 1
                         (fcmp.le 14 1 2)            ; 12 <= 3 -> 0
                         (fcmp.gt 15 1 2)            ; 12 > 3 -> 1
                         (fcmp.gt 16 2 1)            ; 3 > 12 -> 0
                         (fcmp.ge 17 1 2)            ; 12 >= 3 -> 1
                         (fcmp.ge 18 2 3)            ; 12 >= 12 -> 1
                         (fcmp.ge 19 2 1)            ; 3 >= 12 -> 0
                         (fcmp.eq 20 2 3)            ; 12 == 12 -> 1
                         (fcmp.eq 21 1 2)            ; 12 == 3 -> 0
                         (fcmp.ne 22 1 2)            ; 12 != 3 -> 1
                         (fcmp.ne 23 2 3)            ; 12 != 12 -> 0
                         (fcmp.un 24 1 2)            ; ordered -> 0
                         (fcmp.un 25 1 4)            ; NaN -> 1
                         (fcmp.ne 26 1 4)            ; NaN != 3 -> 1
                         (fcmp.lt 27 1 4))           ; NaN < 3 -> 0, sets FSR.IO
                       :setup (lambda (cpu)
                                (setf (aref (mb-r cpu) 1) #x40400000  ; 3.0f
                                      (aref (mb-r cpu) 2) #x41400000  ; 12.0f
                                      (aref (mb-r cpu) 3) #x41400000  ; 12.0f
                                      (aref (mb-r cpu) 4) #x7FC00000))))) ; qNaN
      (check "fcmp-lt-t" (aref (mb-r c) 10) 1)
      (check "fcmp-lt-f" (aref (mb-r c) 11) 0)
      (check "fcmp-le-lt" (aref (mb-r c) 12) 1)
      (check "fcmp-le-eq" (aref (mb-r c) 13) 1)
      (check "fcmp-le-gt" (aref (mb-r c) 14) 0)
      (check "fcmp-gt-t" (aref (mb-r c) 15) 1)
      (check "fcmp-gt-f" (aref (mb-r c) 16) 0)
      (check "fcmp-ge-gt" (aref (mb-r c) 17) 1)
      (check "fcmp-ge-eq" (aref (mb-r c) 18) 1)
      (check "fcmp-ge-lt" (aref (mb-r c) 19) 0)
      (check "fcmp-eq-t" (aref (mb-r c) 20) 1)
      (check "fcmp-eq-f" (aref (mb-r c) 21) 0)
      (check "fcmp-ne-t" (aref (mb-r c) 22) 1)
      (check "fcmp-ne-f" (aref (mb-r c) 23) 0)
      (check "fcmp-un-ord" (aref (mb-r c) 24) 0)
      (check "fcmp-un-nan" (aref (mb-r c) 25) 1)
      (check "fcmp-ne-nan" (aref (mb-r c) 26) 1)
      (check "fcmp-lt-nan" (aref (mb-r c) 27) 0)
      (check "fsr-io-nan" (ldb (byte 1 4) (mb-fsr c)) 1))

    ;; 3. FSR divide-by-zero (DZ bit 3) and fint(NaN) -> #x80000000 + IO (bit 4).
    (let ((c (run-prog '((fdiv 3 1 2)                ; 1.0 / 0.0 -> +Inf, DZ=1
                         (fint 4 5))                 ; NaN -> #x80000000, IO=1
                       :setup (lambda (cpu)
                                (setf (aref (mb-r cpu) 1) #x00000000  ; 0.0f
                                      (aref (mb-r cpu) 2) #x3F800000  ; 1.0f
                                      (aref (mb-r cpu) 5) #x7FC00000))))) ; qNaN
      (check "fdiv-inf" (aref (mb-r c) 3) #x7F800000)
      (check "fsr-dz" (ldb (byte 1 3) (mb-fsr c)) 1)
      (check "fint-nan" (aref (mb-r c) 4) #x80000000)
      (check "fsr-io" (ldb (byte 1 4) (mb-fsr c)) 1)))

  (format t "~A (~D checks)~%" (if ok "PASS" "FAIL") checked)
  (unless ok (error "microblaze_fpu failed")))
