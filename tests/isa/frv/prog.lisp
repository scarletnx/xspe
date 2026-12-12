;;;; prog.lisp - assembled Fujitsu FR-V VLIW program (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises:
;;;;   - Multi-slot VLIW packets (vliw ...) with P=0 / P=1 termination
;;;;   - Counted loop via LCR + BCTRLR summing 1..10 = 55
;;;;   - Predicated conditional execution (SUBICC + CKGT + CADD)
;;;;   - IEEE 754 single-precision FPU (FITOS + FADDS + FMULS + FSTOI)
;;;;   - 40-bit media SIMD dot product (MMULHS + MMACHS + MADDACCS + MRDACC + MOVFG)
;;;;   - PC-relative CALL + BRALR return

(in-package :isa.frv)

(defconstant +org+ #x1000)
(defparameter *prog*
  (coerce
   (frv-assemble
    '(;; VLIW packet 1: initialise gr1=10 (counter), gr2=0 (sum), gr3=1
      (vliw (setlos 1 10)
            (setlos 2 0)
            (setlos 3 1))
      ;; Sum 1..10 into gr2 using subicc + bne
      loop-sum
      (vliw (add 2 2 1)
            (subicc 1 1 0 1)
            (bne 0 0 loop-sum))
      ;; Predicated check: gr2 (55) > 50 -> CR[0]=true -> gr4 = gr2 + 45 = 100
      (vliw (subicc 0 2 0 50)
            (setlos 5 45))
      (ckgt 0 0)
      (cadd 4 2 0 1 5)
      ;; Call subroutine that doubles gr4 via IEEE 754 single FP (100 -> 200)
      (frv-call fp-double)
      ;; Media SIMD dot product: [3, 4] . [5, 6] + [1, 2] . [7, 8] = 15+24+7+16 = 62
      (vliw (sethi 6 #x0003) (setlo 6 #x0004)
            (sethi 7 #x0005) (setlo 7 #x0006))
      (vliw (movgf 10 6) (movgf 11 7))
      (vliw (sethi 6 #x0001) (setlo 6 #x0002)
            (sethi 7 #x0007) (setlo 7 #x0008))
      (vliw (movgf 12 6) (movgf 13 7))
      (mmulhs 0 10 11)
      (mmachs 0 12 13)
      (maddaccs 2 0)
      (mrdacc 14 2)
      (movfg 14 8)
      (bra 0 done)
      fp-double
      (vliw (movgf 0 4) (setlos 9 2))
      (movgf 1 9)
      (vliw (fitos 0 0) (fitos 1 1))
      (fmuls 2 0 1)
      (fstoi 2 2)
      (vliw (movfg 2 4) (bralr 0))
      done
      (ori 0 0 0))
    +org+)
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (39)) *prog*))

(defvar *cpu* (make-frv))
(declaim (type frv *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (with-isa (frv)
      (dotimes (i (length *prog*))
        (set-mem 32 (+ +org+ (ash i 2)) (aref *prog* i))))
    (setf (frv-pc cpu) +org+ (frv-exc cpu) 0)
    (let ((n (frv-run cpu (+ +org+ (ash (length *prog*) 2)) 1000)))
      (host-write-string "packets ") (host-write-dec n)
      (host-write-string " exc ") (host-write-dec (frv-exc cpu))
      (host-newline))
    (host-write-string "sum=") (host-write-dec (frv-gr-read cpu 2))
    (host-write-string " fp2x=") (host-write-dec (frv-gr-read cpu 4))
    (host-write-string " mdot=") (host-write-dec (frv-gr-read cpu 8))
    (host-newline)))

#-ctil (main)
