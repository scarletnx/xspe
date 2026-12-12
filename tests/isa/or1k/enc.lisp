;;;; enc.lisp - OpenRISC 1000 100% encoding coverage, bit-layout checks and encoder round-trips.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.or1k)

;; 1. Verify all 141 generated encodings are defined with semantics (100% coverage)
(let* ((all (or1k-encodings))
       (defined (isa-insn-list 'or1k))
       (missing (remove-if (lambda (e) (find (first e) defined :key #'insn-name)) all)))
  (when missing
    (error "or1k missing generated encodings: ~S" (mapcar #'first missing)))
  (unless (= (length all) 141)
    (error "expected 141 generated OR1K encodings, got ~D" (length all)))
  (format t "generated ~D defined ~D~%" (length all) (length defined)))

;; 2. Verify exact 32-bit encodings against OpenRISC 1000 Architecture Manual [OR1KARCH]
(defparameter *or1k-enc-cases*
  '(((l.add 3 4 5)              #xE0642800)
    ((l.sub 3 4 5)              #xE0642802)
    ((l.addi 3 0 -1)            #x9C60FFFF)
    ((l.ori 3 0 #x1234)         #xA8601234)
    ((l.movhi 3 #xABCD)         #x1860ABCD)
    ((l.macrc 7)                #x18E10000)
    ((l.lwz 5 16 1)             #x84A10010)
    ((l.sw 16 1 5)              #xD4012810)
    ((l.sw -4 1 5)              #xD7E12FFC) ; split16(-4): immhi=#x1F, immlo=#x7FC
    ((l.swa -4 1 5)             #xCFE12FFC) ; erratum-corrected split16
    ((l.mtspr 1 2 #x2801)       #xC0A11001) ; usplit16(#x2801): immhi=5, immlo=1
    ((l.mfspr 3 1 #x0011)       #xB4610011)
    ((l.slli 3 4 5)             #xB8640005)
    ((l.srli 3 4 5)             #xB8640045)
    ((l.srai 3 4 5)             #xB8640085)
    ((l.rori 3 4 5)             #xB86400C5)
    ((l.sfeq 3 4)               #xE4032000)
    ((l.sfne 3 4)               #xE4232000)
    ((l.sfgts 3 4)              #xE5432000)
    ((l.sfltu 3 4)              #xE4832000)
    ((l.j 16)                   #x00000004)
    ((l.jal -8)                 #x07FFFFFE)
    ((l.jr 9)                   #x44004800)
    ((l.jalr 9)                 #x48004800)
    ((l.bf 12)                  #x10000003)
    ((l.bnf -4)                 #x0FFFFFFF)
    ((l.nop)                    #x15000000)
    ((l.sys 7)                  #x20000007)
    ((l.trap 3)                 #x21000003)
    ((l.rfe)                    #x24000000)
    ((lf.add.s 3 4 5)           #xC8642800)
    ((lf.madd.s 3 4 5)          #xC8642807)
    ((lf.add.d (4 0) (6 1) (8 0)) #xC8864210)
    ((lf.sfeq.d (4 1) (6 0))    #xC8043218)))

(let ((n 0))
  (dolist (c *or1k-enc-cases*)
    (let ((got (first (or1k-assemble (list (first c)) 0)))
          (want (second c)))
      (unless (= got want)
        (error "encoding mismatch for ~S: got #x~8,'0X want #x~8,'0X" (first c) got want))
      (incf n)))
  (format t "manual-enc ~D/~D OK~%" n (length *or1k-enc-cases*)))

;; 3. Run-time encoder round-trip for every single one of the 141 instructions
(let ((rt 0))
  (dolist (i (isa-insn-list 'or1k))
    (let* ((fn (symbol-function (or1k-encoder-name (insn-name i))))
           (args (mapcar (lambda (f) (logand #x15555555 (1- (ash 1 (third f))))) (insn-fields i)))
           (word (apply fn args))
           (idx (or1k-decode word)))
      (unless (= idx (insn-index i))
        (error "encoder round-trip failed for ~A: word #x~8,'0X decoded ~D want ~D"
               (insn-name i) word idx (insn-index i)))
      (incf rt)))
  (format t "encoders ~D/~D OK~%" rt (length (isa-insn-list 'or1k))))
