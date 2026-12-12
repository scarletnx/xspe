;;;; enc.lisp - SPARC v9 100% active encoding coverage, manual word checks and encoder round-trips.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

;; 1. Verify every active generated encoding for sparcv9 (:v7, :v8, :v9) has semantics
(let* ((all (sparc-encodings))
       (active (remove-if (lambda (e) (eq (third e) :v8-only)) all))
       (defined (isa-insn-list 'sparc))
       (missing (remove-if (lambda (e) (find (first e) defined :key #'insn-name)) active)))
  (when missing
    (error "sparcv9 missing generated encodings: ~S" (mapcar #'first missing)))
  (unless (= (length active) (length defined))
    (error "expected ~D active sparcv9 encodings, got ~D defined" (length active) (length defined)))
  (format t "generated ~D active ~D defined ~D~%" (length all) (length active) (length defined)))

;; 2. Verify exact 32-bit encodings against SPARC Architecture Manual v8/v9
(defparameter *sparc-enc-cases*
  '(((nop)                       #x01000000) ; sethi 0, %g0
    ((sethi #x12345 1)          #x03012345) ; sethi %hi(0x12345<<10), %g1
    ((add 1 2 3)                 #x86004002) ; add %g1, %g2, %g3
    ((addi 1 -1 3)               #x86007FFF) ; add %g1, -1, %g3
    ((subcc 8 9 0)               #x80A20009) ; subcc %o0, %o1, %g0 (cmp %o0, %o1)
    ((or 0 1 2)                  #x84100001) ; or %g0, %g1, %g2 (mov %g1, %g2)
    ((mulx 8 9 10)               #x944A0009) ; mulx %o0, %o1, %o2
    ((sllxi 8 33 9)              #x932A3021) ; sllx %o0, 33, %o1
    ((popc 8 9)                  #x93700008) ; popc %o0, %o1
    ((savei 14 -96 14)           #x9DE3BFA0) ; save %sp, -96, %sp
    ((restore 0 0 0)             #x81E80000) ; restore %g0, %g0, %g0
    ((jmpli 31 8 0)              #x81C7E008) ; ret (jmpl %i7+8, %g0)
    ((jmpli 15 8 0)              #x81C3E008) ; retl (jmpl %o7+8, %g0)
    ((returni 31 8)              #x81CFE008) ; return %i7+8
    ((call 16)                   #x40000004) ; call .+16
    ((bicc 0 8 12)               #x10800003) ; ba .+12
    ((bicc 1 1 -8)               #x22BFFFFE) ; be,a .-8
    ((bpcc 0 9 1 0 1 16)         #x12680004) ; bne,pt %xcc, .+16
    ((bpr 0 5 1 8 -4)            #x0AFA3FFF) ; brnz,pt %o0, .-4
    ((lduwi 14 16 8)             #xD003A010) ; ld [%sp+16], %o0
    ((stxi 14 -8 8)              #xD073BFF8) ; stx %o0, [%sp-8]
    ((casa 8 #x80 9 10)          #xD5E21009) ; casa [%o0] 0x80, %o1, %o2
    ((fadds 2 4 6)               #x8DA08824) ; fadds %f2, %f4, %f6
    ((fmuld 2 4 6)               #x8DA08944) ; fmuld %f2, %f4, %f6
    ((fcmpd 0 2 4)               #x81A88A44) ; fcmpd %fcc0, %f2, %f4
    ((done)                      #x81F00000)
    ((retry)                     #x83F00000)))

(let ((n 0))
  (dolist (c *sparc-enc-cases*)
    (let ((got (first (sparc-assemble (list (first c)) 0)))
          (want (second c)))
      (unless (= got want)
        (error "encoding mismatch for ~S: got #x~8,'0X want #x~8,'0X" (first c) got want))
      (incf n)))
  (format t "manual-enc ~D/~D OK~%" n (length *sparc-enc-cases*)))

;; 3. Run-time encoder round-trip for every single active sparcv9 instruction
(let ((rt 0))
  (dolist (i (isa-insn-list 'sparc))
    (let* ((fn (symbol-function (sparc-encoder-name (insn-name i))))
           (args (mapcar (lambda (f) (logand #x15555555 (1- (ash 1 (third f))))) (insn-fields i)))
           (word (apply fn args))
           (idx (sparc-decode word)))
      (unless (= idx (insn-index i))
        (error "encoder round-trip failed for ~A: word #x~8,'0X decoded ~D want ~D"
               (insn-name i) word idx (insn-index i)))
      (incf rt)))
  (format t "encoders ~D/~D OK~%" rt (length (isa-insn-list 'sparc))))
