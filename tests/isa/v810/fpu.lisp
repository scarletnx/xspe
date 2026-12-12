;;;; fpu.lisp - NEC V810 IEEE 754 single-precision FPU and VUE extension tests (XB, XH, REV, MPYHW).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

(defun check (tag got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" tag got want)))

(defun run-prog (cpu prog &optional (org #x10000) (max 500))
  (let ((end (v810-load-program prog org)))
    (v810-reset-pc cpu org)
    (v810-run cpu end max)))

;; 1. IEEE 754 single-precision FPU: CVT.WS, ADDF.S, SUBF.S, MULF.S, DIVF.S, CMPF.S, CVT.SW, TRNC.SW
(let ((cpu (make-v810)))
  (run-prog cpu
    '((addi 7 0 1)                      ; r1 = 7
      (addi 2 0 2)                      ; r2 = 2
      (cvt.ws 1 3)                      ; r3 = 7.0f
      (cvt.ws 2 4)                      ; r4 = 2.0f
      (divf.s 4 3)                      ; r3 = 3.5f
      (addf.s 4 3)                      ; r3 = 5.5f
      (mulf.s 4 3)                      ; r3 = 11.0f
      (addi 3 0 5)
      (cvt.ws 5 6)                      ; r6 = 3.0f
      (subf.s 6 3)                      ; r3 = 8.0f
      (cmpf.s 4 3)                      ; 8.0f > 2.0f -> Z=0, S=0
      (setf 15 7)                       ; BGT -> 1
      ;; Test RNE (cvt.sw) vs RTZ (trnc.sw) on 3.75f
      (addi 15 0 8)
      (cvt.ws 8 9)                      ; 15.0f
      (addi 4 0 10)
      (cvt.ws 10 11)                    ; 4.0f
      (divf.s 11 9)                     ; 3.75f
      (cvt.sw 9 12)                     ; RNE -> 4
      (trnc.sw 9 13)))                  ; RTZ -> 3
  (check "fpu-arith" (aref (v810-r cpu) 3) (f32-bits 8.0))
  (check "cmpf-gt" (aref (v810-r cpu) 7) 1)
  (check "cvt-sw-rne" (aref (v810-r cpu) 12) 4)
  (check "trnc-sw-rtz" (aref (v810-r cpu) 13) 3))

;; 2. VUE extensions: XB, XH, REV, MPYHW
(let ((cpu (make-v810)))
  (run-prog cpu
    '((movhi #x1234 0 1)
      (ori #x5678 1 1)                  ; r1 = #x12345678
      (mov 1 2)
      (xb 0 2)                          ; #x12347856
      (mov 1 3)
      (xh 0 3)                          ; #x56781234
      (movhi #x8000 0 4)
      (ori #x0003 4 4)                  ; #x80000003
      (rev 4 5)                         ; #xC0000001
      (addi -100 0 6)
      (addi 250 0 7)
      (mpyhw 6 7)))                     ; 250 * -100 = -25000 (#xFFFF9E58)
  (check "vue-xb" (aref (v810-r cpu) 2) #x12347856)
  (check "vue-xh" (aref (v810-r cpu) 3) #x56781234)
  (check "vue-rev" (aref (v810-r cpu) 5) #xC0000001)
  (check "vue-mpyhw" (aref (v810-r cpu) 7) #xFFFF9E58))

(format t "v810_fpu OK~%")
