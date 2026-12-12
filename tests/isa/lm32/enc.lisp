;;;; enc.lisp - LatticeMico32 100% encoding coverage, manual checks and encoder round-trips.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

;; 1. Verify all 62 generated encodings are defined with semantics on lm32
(let* ((all (lm32-encodings))
       (defined (isa-insn-list 'lm32))
       (missing (remove-if (lambda (e) (find (first e) defined :key #'insn-name)) all)))
  (when missing
    (error "lm32 missing generated encodings: ~S" (mapcar #'first missing)))
  (unless (= (length all) 62)
    (error "expected 62 generated LM32 encodings, got ~D" (length all)))
  (format t "generated ~D defined ~D~%" (length all) (length defined)))

;; 2. Verify exact 32-bit encodings against LatticeMico32 Processor Reference Manual
(defparameter *lm32-enc-cases*
  '(((nop)               #x34000000) ; addi r0, r0, 0
    ((add 3 1 2)         #xB4221800) ; add r3, r1, r2
    ((addi 3 1 -1)       #x3423FFFF) ; addi r3, r1, -1
    ((sub 3 1 2)         #xC8221800) ; sub r3, r1, r2
    ((orhi 1 0 #x1234)   #x78011234) ; orhi r1, r0, 0x1234
    ((ori 1 1 #x5678)    #x38215678) ; ori r1, r1, 0x5678
    ((mul 3 1 2)         #x88221800) ; mul r3, r1, r2
    ((divu 3 1 2)        #x8C221800) ; divu r3, r1, r2
    ((modu 3 1 2)        #xC4221800) ; modu r3, r1, r2
    ((sl 3 1 2)          #xBC221800) ; sl r3, r1, r2
    ((sli 3 1 5)         #x3C230005) ; sli r3, r1, 5
    ((sextb 2 1)         #xB0201000) ; sextb r2, r1
    ((sexth 2 1)         #xDC201000) ; sexth r2, r1
    ((lw 2 1 16)         #x28220010) ; lw r2, (r1+16)
    ((sw 1 -4 2)         #x5822FFFC) ; sw (r1-4), r2
    ((be 1 2 12)         #x44220003) ; be r1, r2, .+12
    ((bne 1 2 -8)        #x5C22FFFE) ; bne r1, r2, .-8
    ((bi 16)             #xE0000004) ; bi .+16
    ((calli 16)          #xF8000004) ; calli .+16
    ((ret)               #xC3A00000) ; b ra (r29)
    ((eret)              #xC3C00000) ; b ea (r30)
    ((bret)              #xC3E00000) ; b ba (r31)
    ((rcsr 1 6)          #x90C00800) ; rcsr r1, CFG(6)
    ((wcsr 7 1)          #xD0E10000) ; wcsr EBA(7), r1
    ((break)             #xAC000002) ; break
    ((scall)             #xAC000007))) ; scall

(let ((n 0))
  (dolist (c *lm32-enc-cases*)
    (let ((got (first (lm32-assemble (list (first c)) 0)))
          (want (second c)))
      (unless (= got want)
        (error "encoding mismatch for ~S: got #x~8,'0X want #x~8,'0X" (first c) got want))
      (incf n)))
  (format t "manual-enc ~D/~D OK~%" n (length *lm32-enc-cases*)))

;; 3. Run-time encoder round-trip for every single one of the 62 instructions
(let ((rt 0))
  (dolist (i (isa-insn-list 'lm32))
    (let* ((fn (symbol-function (lm32-encoder-name (insn-name i))))
           (args (mapcar (lambda (f) (logand #x15555555 (1- (ash 1 (third f))))) (insn-fields i)))
           (word (apply fn args))
           (idx (lm32-decode word)))
      (unless (= idx (insn-index i))
        (error "encoder round-trip failed for ~A: word #x~8,'0X decoded ~D want ~D"
               (insn-name i) word idx (insn-index i)))
      (incf rt)))
  (format t "encoders ~D/~D OK~%" rt (length (isa-insn-list 'lm32))))
