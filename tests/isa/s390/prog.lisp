;;;; prog.lisp - z/Architecture program (Fibonacci + 64-bit load/store + BFP) evaluated and lowered to C99.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

(defvar *prog-cpu* (make-s390))
(declaim (type s390 *prog-cpu*))

(defmacro load-s390-prog (base forms)
  (let ((bytes (s390-assemble forms base)))
    `(progn
       ,@(loop for b in bytes for off from 0
               collect `(s390-store 8 ,(+ base off) ,b)))))

(defun s390-demo ()
  (let ((cpu *prog-cpu*))
    (load-s390-prog #x1000
      ((lghi :r1 1 :i2 0)                        ; a = 0
       (lghi :r1 2 :i2 1)                        ; b = 1
       (lghi :r1 3 :i2 20)                       ; n = 20
       fib-loop
       (agrk :r1 4 :r2 1 :r3 2)                  ; t = a + b
       (lgr  :r1 1 :r2 2)                        ; a = b
       (lgr  :r1 2 :r2 4)                        ; b = t
       (brctg :r1 3 :ri fib-loop)                ; if --n != 0 goto fib-loop
       (lghi :r1 5 :i2 #x2000)
       (stg  :r1 1 :x2 0 :b1 5 :dl 0 :dh 0)
       (lg   :r1 6 :x2 0 :b1 5 :dl 0 :dh 0)
       (cdgbra :r1 0 :r2 6 :m3 0 :m4 0)
       (adbr   :r1 0 :r2 0)
       (cgdbra :r1 7 :r2 0 :m3 0 :m4 0)
       (svc  :i2 7)))
    (zarch-start cpu #x1000)
    (let ((steps (zarch-run cpu 200)))
      (host-write-string "steps=") (host-write-dec steps)
      (host-write-string " fib20=") (host-write-dec (aref (s390-g cpu) 6))
      (host-write-string " doubled=") (host-write-dec (aref (s390-g cpu) 7))
      (host-write-string " svc=") (host-write-dec (s390-svc-code cpu))
      (host-newline)))
  0)

(define-entry main "main" ()
  (s390-demo))

#-ctil (main)
