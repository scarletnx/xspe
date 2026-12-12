;;;; modelv810.lisp - Standard NEC V810 uPD70732 model tests (87 base insns, VUE ops excluded).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

(defun check (tag got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" tag got want)))

(let* ((all (v810-encodings))
       (base (remove-if-not (lambda (e) (eq (third e) :v810)) all))
       (defined (isa-insn-list 'v810)))
  (unless (= (length defined) (length base))
    (error "expected ~D base v810 insns, got ~D" (length base) (length defined)))
  (when (find 'mpyhw defined :key #'insn-name)
    (error "base v810 should not include vue instruction mpyhw"))
  (format t "v810-base ~D~%" (length defined)))

;; Base uPD70732 arithmetic + FPU
(let ((cpu (make-v810)))
  (let ((end (v810-load-program
              '((addi 20 0 1)
                (addi 22 0 2)
                (add 1 2)
                (cvt.ws 2 3))
              #x10000)))
    (v810-reset-pc cpu #x10000)
    (v810-run cpu end 50))
  (check "base-add" (aref (v810-r cpu) 2) 42)
  (check "base-cvt" (aref (v810-r cpu) 3) (f32-bits 42.0)))

(format t "v810_base OK~%")
