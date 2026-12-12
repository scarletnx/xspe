;;;; enc.lisp - TI MSP430X 100% encoding coverage, manual word checks and encoder round-trips.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.msp430)

;; 1. Verify all 52 generated encodings are defined with semantics on msp430x
(let* ((all (msp430-encodings))
       (defined (isa-insn-list 'msp430))
       (missing (remove-if (lambda (e) (find (first e) defined :key #'insn-name)) all)))
  (when missing
    (error "msp430x missing generated encodings: ~S" (mapcar #'first missing)))
  (unless (= (length all) 52)
    (error "expected 52 generated MSP430/X encodings, got ~D" (length all)))
  (format t "generated ~D defined ~D~%" (length all) (length defined)))

;; 2. Verify exact 16-bit encodings against TI MSP430x5xx/6xx Family User's Guide [MSP430UG]
(defparameter *msp430-enc-cases*
  '(((nop)               #x4303) ; mov #0, R3
    ((ret)               #x4130) ; mov @SP+, PC
    ((mov 4 0 0 0 5)     #x4405) ; mov.w R4, R5
    ((mov 0 0 0 3 5)     #x4035) ; mov.w #imm, R5
    ((add 3 0 0 1 5)     #x5315) ; inc R5 (add #1, R5)
    ((add 3 0 0 2 5)     #x5325) ; incd R5 (add #2, R5)
    ((sub 3 0 0 1 5)     #x8315) ; dec R5 (sub #1, R5)
    ((dadd 4 0 1 0 5)    #xA445) ; dadd.b R4, R5
    ((rrc 0 0 5)         #x1005) ; rrc.w R5
    ((swpb 0 5)          #x1085) ; swpb R5
    ((rra 0 0 5)         #x1105) ; rra.w R5
    ((sxt 0 5)           #x1185) ; sxt R5
    ((push 0 0 5)        #x1205) ; push.w R5
    ((call 3 0)          #x12B0) ; call #imm
    ((reti)              #x1300) ; reti
    ((jnz -2)            #x23FF) ; jnz $-2 (disp10 = -1)
    ((jmp 0)             #x3C00) ; jmp $+2
    ((mova-imm #xA 5)    #x0A85) ; mova #0xAxxxx, R5
    ((adda 4 5)          #x04E5) ; adda R4, R5
    ((rrcm 3 0 5)        #x0C45) ; rrcm.a #4, R5
    ((rrum 1 1 5)        #x0755) ; rrum.w #2, R5
    ((calla-imm 1)       #x13B1) ; calla #0x1xxxx
    ((pushm 0 3 10)      #x143A) ; pushm.a #4, R10
    ((popm 1 3 10)       #x173A) ; popm.w #4, R10
    ((ext 0 0 0 2)       #x1802))) ; ext al=0, rep=3

(let ((n 0))
  (dolist (c *msp430-enc-cases*)
    (let ((got (first (msp430-assemble (list (first c)) 0)))
          (want (second c)))
      (unless (= got want)
        (error "encoding mismatch for ~S: got #x~4,'0X want #x~4,'0X" (first c) got want))
      (incf n)))
  (format t "manual-enc ~D/~D OK~%" n (length *msp430-enc-cases*)))

;; 3. Run-time encoder round-trip for every single one of the 52 encodings
(let ((rt 0))
  (dolist (i (isa-insn-list 'msp430))
    (let* ((fn (symbol-function (msp430-encoder-name (insn-name i))))
           (args (mapcar (lambda (f) (logand #x5555 (1- (ash 1 (third f))))) (insn-fields i)))
           (word (apply fn args))
           (idx (msp430-decode word)))
      (unless (= idx (insn-index i))
        (error "encoder round-trip failed for ~A: word #x~4,'0X decoded ~D want ~D"
               (insn-name i) word idx (insn-index i)))
      (incf rt)))
  (format t "encoders ~D/~D OK~%" rt (length (isa-insn-list 'msp430))))
