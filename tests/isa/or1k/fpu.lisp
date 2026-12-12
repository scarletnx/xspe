;;;; fpu.lisp - OpenRISC 1000 ORFPX32 (single) and ORFPX64A32 (double) IEEE 754 tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.or1k)

(defun check (label got want)
  (unless (= got want)
    (error "FAIL ~A: got #x~X, want #x~X" label got want)))

(defun run-seq (cpu prog &key (org #x5000))
  (let ((end (or1k-load-program prog org)))
    (or1k-reset-pc cpu org)
    (or1k-run cpu end 200)))

;;; ---- ORFPX32 single-precision ---------------------------------------------
(let ((cpu (make-or1k)))
  ;; r1 = 3.5f (#x40600000), r2 = 2.0f (#x40000000), r3 = 1.0f (#x3F800000), r10 = qNaN (#x7FC00000)
  (setf (aref (or1k-r cpu) 1) #x40600000
        (aref (or1k-r cpu) 2) #x40000000
        (aref (or1k-r cpu) 3) #x3F800000
        (aref (or1k-r cpu) 10) #x7FC00000)
  (run-seq cpu '((lf.add.s 4 1 2)     ; 5.5f  = #x40B00000
                 (lf.sub.s 5 1 2)     ; 1.5f  = #x3FC00000
                 (lf.mul.s 6 1 2)     ; 7.0f  = #x40E00000
                 (lf.div.s 7 6 2)     ; 3.5f  = #x40600000
                 (lf.rem.s 8 6 2)     ; rem(7.0, 2.0) = -1.0f = #xBF800000 (IEEE nearest even!)
                 (lf.madd.s 3 1 2)    ; 1.0 + 3.5*2.0 = 8.0f = #x41000000
                 (lf.ftoi.s 9 3)      ; 8
                 (lf.itof.s 11 9)     ; 8.0f = #x41000000
                 (lf.sfeq.s 3 11)     ; F = 1
                 (l.cmov 12 9 0)
                 (lf.sflt.s 2 1)      ; 2.0 < 3.5 -> F = 1
                 (l.cmov 13 9 0)
                 (lf.sfun.s 10 1)     ; NaN unordered -> F = 1
                 (l.cmov 14 9 0)
                 (lf.sfne.s 10 1)     ; ordered ne with NaN -> F = 0
                 (l.cmov 15 9 0)
                 (lf.sfune.s 10 1)    ; unordered ne with NaN -> F = 1
                 (l.cmov 16 9 0)))
  (check "add.s" (aref (or1k-r cpu) 4) #x40B00000)
  (check "sub.s" (aref (or1k-r cpu) 5) #x3FC00000)
  (check "mul.s" (aref (or1k-r cpu) 6) #x40E00000)
  (check "div.s" (aref (or1k-r cpu) 7) #x40600000)
  (check "rem.s" (aref (or1k-r cpu) 8) #xBF800000)
  (check "madd.s" (aref (or1k-r cpu) 3) #x41000000)
  (check "ftoi.s" (aref (or1k-r cpu) 9) 8)
  (check "itof.s" (aref (or1k-r cpu) 11) #x41000000)
  (check "sfeq.s" (aref (or1k-r cpu) 12) 8)
  (check "sflt.s" (aref (or1k-r cpu) 13) 8)
  (check "sfun.s" (aref (or1k-r cpu) 14) 8)
  (check "sfne.s nan" (aref (or1k-r cpu) 15) 0)
  (check "sfune.s nan" (aref (or1k-r cpu) 16) 8))

;;; ---- ORFPX64A32 double-precision on GPR pairs (incl. offset bit = 1) ------
(let ((cpu (make-or1k)))
  ;; pair (2, 0) -> r2:r3 = 6.25d (#x4019000000000000)
  ;; pair (4, 1) -> r4:r6 = 2.5d  (#x4004000000000000)
  (or1k-dreg-write cpu 2 0 #x4019000000000000)
  (or1k-dreg-write cpu 4 1 #x4004000000000000)
  (or1k-dreg-write cpu 8 0 #x3FF0000000000000) ; 1.0d
  (run-seq cpu '((lf.add.d (10 0) (2 0) (4 1))  ; 8.75d = #x4021800000000000
                 (lf.div.d (12 0) (2 0) (4 1))  ; 2.5d  = #x4004000000000000
                 (lf.madd.d (8 0) (2 0) (4 1))  ; 1 + 6.25*2.5 = 16.625d = #x4030A00000000000
                 (lf.ftoi.d (14 0) (12 0))      ; 2.5 -> RNE = 2
                 (lf.itof.d (16 0) (14 0))      ; 2.0d = #x4000000000000000
                 (lf.sfgt.d (10 0) (16 0))      ; 8.75 > 2.0 -> F=1
                 (l.addi 20 0 1)
                 (l.cmov 21 20 0)))
  (check "add.d" (or1k-dreg-read cpu 10 0) #x4021800000000000)
  (check "div.d" (or1k-dreg-read cpu 12 0) #x4004000000000000)
  (check "madd.d" (or1k-dreg-read cpu 8 0) #x4030A00000000000)
  (check "ftoi.d" (or1k-dreg-read cpu 14 0) 2)
  (check "itof.d" (or1k-dreg-read cpu 16 0) #x4000000000000000)
  (check "sfgt.d" (aref (or1k-r cpu) 21) 1))

(format t "or1k_fpu OK~%")
