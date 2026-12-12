;;;; prog.lisp - sum the integers from 10 to 1 in a DEX loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dex)
(defvar *cpu* (make-dex))
(declaim (type dex *cpu*))

(defmacro load-method (&rest forms)
  (let ((units (loop for form in forms append (apply #'dex-assemble form))))
    `(progn
       ,@(loop for unit in units for i from 0 collect `(setf (aref (dex-code *cpu*) ,i) ,unit))
       (setf (dex-limit *cpu*) ,(length units)))))

(define-entry main "main" ()
  (load-method ("const/16" :a 0 :b 10) ("const/4" :a 1 :b 0)
               ("add-int/2addr" :a 1 :b 0) ("add-int/lit8" :a 0 :b 0 :c -1)
               ("if-gtz" :a 0 :b -3) ("return" :a 1))
  (host-write-dec (dex-run *cpu* 100))
  (host-write-string " ")
  (host-write-dec (dex-result *cpu*))
  (host-newline)
  ;; Read all five units and preserve both halves across an odd pair move.
  (setf (dex-pc *cpu*) 0 (dex-exc *cpu*) 0)
  (load-method ("const-wide" :b #x123456789abcdef0) ("move-wide" :a 1) ("return-wide" :a 1))
  (host-write-dec (dex-run *cpu* 10))
  (host-write-string " ")
  (host-write-hex (dex-result *cpu*) 16)
  (host-newline))
