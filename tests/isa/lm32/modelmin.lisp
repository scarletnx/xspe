;;;; modelmin.lisp - Minimal LatticeMico32 model tests (base 49 insns, CFG feature bits 0).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

(defun check (tag got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" tag got want)))

(let* ((all (lm32-encodings))
       (base (remove-if-not (lambda (e) (eq (third e) :base)) all))
       (defined (isa-insn-list 'lm32)))
  (unless (= (length defined) (length base))
    (error "expected ~D base lm32min insns, got ~D" (length base) (length defined)))
  (when (find 'mul defined :key #'insn-name)
    (error "lm32min should not include mul"))
  (format t "lm32-min ~D~%" (length defined)))

;; CFG feature bits [4:0] are all 0 on lm32min, and base arithmetic runs cleanly
(let ((cpu (make-lm32)))
  (let ((end (lm32-load-program
              '((rcsr 1 6)
                (mvi 2 20)
                (addi 3 2 22))
              #x10000)))
    (lm32-reset-pc cpu #x10000)
    (lm32-run cpu end 50))
  (check "cfg-min-zero" (logand (aref (lm32-r cpu) 1) #x1F) 0)
  (check "base-addi" (aref (lm32-r cpu) 3) 42))

(format t "lm32_min OK~%")
