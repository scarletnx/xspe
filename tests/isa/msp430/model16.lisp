;;;; model16.lisp - Classic 16-bit TI MSP430 model tests (27 base insns, 16-bit wrap, MSP430X excluded).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.msp430)

(defun check (tag got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" tag got want)))

(let* ((all (msp430-encodings))
       (base (remove-if-not (lambda (e) (eq (third e) :msp430)) all))
       (defined (isa-insn-list 'msp430)))
  (unless (= (length defined) (length base))
    (error "expected ~D base msp430 insns, got ~D" (length base) (length defined)))
  (when (find 'mova-reg defined :key #'insn-name)
    (error "classic msp430 should not include msp430x mova-reg"))
  (format t "msp430-base ~D~%" (length defined)))

;; Classic 16-bit CALL/RET, RETI, and 16-bit address wrap
(let ((cpu (make-msp430)))
  (let ((end (msp430-load-program
              '((mov 0 0 0 3 1) #x2000          ; SP = 0x2000
                (mov 0 0 0 3 4) #xFFFF
                (add 3 0 0 1 4)                 ; wraps to 0x0000 (16-bit!), C=1, Z=1
                (call 3 0) (word helper)
                (jmp done16)
                helper
                (mov 0 0 0 3 5) #xBEEF
                (ret)
                done16
                (nop))
              #x1000)))
    (msp430-reset-pc cpu #x1000)
    (msp430-run cpu end 100))
  (check "16bit-wrap" (msp430-rget cpu 4) 0)
  (check "16bit-cz" (logand (msp430-sr cpu) 3) 3)
  (check "16bit-call-ret" (msp430-rget cpu 5) #xBEEF))

(format t "msp430_16 OK~%")
