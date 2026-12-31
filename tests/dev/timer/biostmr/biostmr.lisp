;;;; biostmr.lisp - tests of the BIOS timer of Intel's ISA bridges.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.timer.biostmr)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~X, want ~X" label got want)))

(defvar *d* (make-biostmr))
(defun word (us) (+ (biostmr-read *d* 0 us) (* 256 (biostmr-read *d* 1 us))))
(check "0 after reset" (word 5) 0)
(biostmr-write *d* 0 #x34 1000)
(biostmr-write *d* 1 #x12 1000)
(check "the count written" (word 1000) #x1234)
(check "one less a microsecond" (word 1010) (- #x1234 10))
(check "the last one" (word (+ 1000 #x1233)) 1)
(check "it stays at 0" (list (word (+ 1000 #x1234)) (word 1000000)) '(0 0))
