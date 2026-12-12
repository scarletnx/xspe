;;;; model5.lisp - AVR5 enhanced 16-bit PC core checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.avr)

(let ((n (length (isa-insn-list 'avr))))
  (unless (= n 83)
    (error "avr5 expected 83 instructions, got ~D" n))
  ;; avr5 lacks EIND/ELPM/DES/RMW/TINY
  (dolist (absent '(eijmp eicall elpm elpm-z spm-z+ des xch las lac lat lds16 sts16 ld-yz st-yz))
    (when (find absent (isa-insn-list 'avr) :key #'insn-name)
      (error "avr5 should not define ~A" absent)))
  ;; Verify 2-byte PC push/pop on CALL/RET
  (let ((cpu (make-avr)))
    (setf (avr-sp cpu) #x04FF)
    (avr-load-program '((ldi 16 #x5A) (ret)) #x0200)
    (avr-load-program '((call #x0200) (nop)) #x0100)
    (setf (avr-pc cpu) #x0100 (avr-exc cpu) 0)
    (avr-step cpu) ; call -> pushes 2 bytes: SP = #x04FD
    (unless (= (avr-sp cpu) #x04FD)
      (error "avr5 call should push 2 bytes, SP=#x~4,'0X" (avr-sp cpu)))
    (avr-run cpu #x0102 10)
    (unless (and (= (aref (avr-r cpu) 16) #x5A) (= (avr-sp cpu) #x04FF))
      (error "avr5 call/ret failed")))
  (format t "avr5 ~D insns OK~%" n))
