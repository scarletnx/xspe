;;;; a57fused.lisp - the A64's fused multiply-adds recompiled for x86-64-v3, results and flags against the interpreter's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A host without AVX-512 tells the A64's underflow, before rounding, from its own flags with the rounding toward zero
;;;; (src/core/fflagform.lisp's TINY-TOWARD-ZERO), so each of these blocks changes MXCSR and puts it back. One program an
;;;; instruction, singles and doubles, run on every triple of values that sit at an edge: zeros, the least normal and its
;;;; neighbours, a pair whose product takes a last bit from the least normal, infinities, NaNs. In each rounding mode,
;;;; and once with FPCR's FZ and DN. Printed: the cases, those with an underflow, those of them whose result is the least
;;;; normal itself (an x86's own flag says no there), and how many differ. Then one flag changed by hand, which the
;;;; comparison must see.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +org+ #x40000000 "the code's address, 16 bytes a program")
  (defconstant +values+ 15 "values of an operand")
  (defparameter *programs*
    '(("fmadd s" fmadd-float 32 3 :ftype 0 :rm 1 :ra 2 :rn 0 :rd 3) ("fmadd d" fmadd-float 64 3 :ftype 1 :rm 1 :ra 2 :rn 0 :rd 3)
      ("fmsub s" fmsub-float 32 3 :ftype 0 :rm 1 :ra 2 :rn 0 :rd 3) ("fmsub d" fmsub-float 64 3 :ftype 1 :rm 1 :ra 2 :rn 0 :rd 3)
      ("fnmadd s" fnmadd-float 32 3 :ftype 0 :rm 1 :ra 2 :rn 0 :rd 3) ("fnmadd d" fnmadd-float 64 3 :ftype 1 :rm 1 :ra 2 :rn 0 :rd 3)
      ("fnmsub s" fnmsub-float 32 3 :ftype 0 :rm 1 :ra 2 :rn 0 :rd 3) ("fnmsub d" fnmsub-float 64 3 :ftype 1 :rm 1 :ra 2 :rn 0 :rd 3)
      ("fmla 4s" fmla-advsimd-vec 32 3 :q 1 :sz 0 :rm 1 :rn 0 :rd 3) ("fmla 2d" fmla-advsimd-vec 64 3 :q 1 :sz 1 :rm 1 :rn 0 :rd 3)
      ("fmls s[1]" fmls-advsimd-elt 32 3 :sz 0 :l 1 :m 0 :rm 1 :h 0 :rn 0 :rd 3) ("fmls d[1]" fmls-advsimd-elt 64 3 :sz 1 :l 0 :m 0 :rm 1 :h 1 :rn 0 :rd 3)
      ("frecps s" frecps-advsimd 32 2 :sz 0 :rm 1 :rn 0 :rd 3) ("frecps d" frecps-advsimd 64 2 :sz 1 :rm 1 :rn 0 :rd 3)
      ("frsqrts s" frsqrts-advsimd 32 2 :sz 0 :rm 1 :rn 0 :rd 3) ("frsqrts d" frsqrts-advsimd 64 2 :sz 1 :rm 1 :rn 0 :rd 3))
    "each program: its name, its instruction, a lane's bits, how many operands vary, the fields"))
(defconstant +end+ (+ +org+ #x1000) "in the next page, so in no block of a program")

(defmacro define-programs ()
  (let ((n (length *programs*)))
    `(progn
       (defconstant +programs+ ,n)
       (declaim (type (simple-array u32 (,n)) *word* *back*) (type (simple-array u8 (,n)) *lane* *vary*))
       (defparameter *word* (make-array ,n :element-type '(unsigned-byte 32)
                                           :initial-contents ',(loop for (nil insn nil nil . fields) in *programs*
                                                                     collect (apply #'isa-encode 'isa.a64::a64 (intern (symbol-name insn) :isa.a64) fields))))
       (defparameter *back* (make-array ,n :element-type '(unsigned-byte 32)
                                           :initial-contents ',(loop for i below n
                                                                     collect (isa-encode 'isa.a64::a64 'isa.a64::b-uncond :imm26 (ash (- #x1000 (+ (* 16 i) 4)) -2)))))
       (defparameter *lane* (make-array ,n :element-type '(unsigned-byte 8) :initial-contents ',(mapcar #'third *programs*)))
       (defparameter *vary* (make-array ,n :element-type '(unsigned-byte 8) :initial-contents ',(mapcar #'fourth *programs*)))
       (defun say-program (i)
         (declare (type u32 i))
         (case i ,@(loop for p in *programs* for i from 0 collect `(,i (host-write-string ,(first p)))) (t nil))
         nil))))
(define-programs)

;; 2^-80 times itself is a last bit and more under the least single's, 2^-550 the same for a double
(declaim (type (simple-array u64 (15)) *singles* *doubles*))
(defparameter *singles*
  (make-array 15 :element-type '(unsigned-byte 64)
                 :initial-contents '(0 #x80000000 #x00800000 #x80800000 1 #x007FFFFF #x3F800000 #xBF7FFFFF #x17800000 #x97800000
                                     #x7F800000 #xFF800000 #x7FC00001 #x7F800001 #x7F7FFFFF)))
(defparameter *doubles*
  (make-array 15 :element-type '(unsigned-byte 64)
                 :initial-contents '(0 #x8000000000000000 #x0010000000000000 #x8010000000000000 1 #x000FFFFFFFFFFFFF
                                     #x3FF0000000000000 #xBFEFFFFFFFFFFFFF #x1D90000000000000 #x9D90000000000000
                                     #x7FF0000000000000 #xFFF0000000000000 #x7FF8000000000001 #x7FF0000000000001
                                     #x7FEFFFFFFFFFFFFF)))

(declaim (type isa.a64::a64 *a* *b*))
(defvar *a* (isa.a64::make-a64))
(defvar *b* (isa.a64::make-a64))

(defun operand (bits k)
  "the register of the value K: each lane of BITS has another of the values, the lowest the K-th"
  (declare (type u8 bits) (type u32 k))
  (let ((v 0))
    (declare (type (unsigned-byte 128) v))
    (if (= bits 32)
        (dotimes (j 4) (setq v (logior v (ash (aref *singles* (mod (+ k (* 4 j)) +values+)) (* 32 j)))))
        (dotimes (j 2) (setq v (logior v (ash (aref *doubles* (mod (+ k (* 7 j)) +values+)) (* 64 j))))))
    v))

(defun init (cpu)
  "CPU at EL1 with its MMU off"
  (declare (type isa.a64::a64 cpu))
  (setf (isa.a64::a64-mpidr cpu) #x80000000 (isa.a64::a64-rvbar cpu) +org+)
  (isa.a64::a64-reset cpu)
  (setf (aref (isa.a64::a64-sr cpu) isa.a64::+sr-scr-el3+) #x401
        (aref (isa.a64::a64-sr cpu) isa.a64::+sr-hcr-el2+) (ash 1 31)
        (aref (isa.a64::a64-sr cpu) isa.a64::+sr-cpacr-el1+) (ash 3 20))
  (isa.a64::a64-set-pstate cpu #x3C5)   ; EL1h, interrupts masked
  (isa.a64::a64-tlb-flush cpu)
  nil)

(defun begin (cpu i fpcr va vb vc)
  "CPU at the program I with its operands, the third in the result's register too (FMLA, FMLS add to it)"
  (declare (type isa.a64::a64 cpu) (type u32 i fpcr) (type (unsigned-byte 128) va vb vc))
  (setf (isa.a64::a64-pc cpu) (+ +org+ (* 16 i)) (isa.a64::a64-npc cpu) (+ +org+ (* 16 i))
        (isa.a64::a64-fpcr cpu) fpcr (isa.a64::a64-fpsr cpu) 0
        (aref (isa.a64::a64-v cpu) 0) va (aref (isa.a64::a64-v cpu) 1) vb
        (aref (isa.a64::a64-v cpu) 2) vc (aref (isa.a64::a64-v cpu) 3) vc)
  nil)

(defun same-p ()
  (and (= (isa.a64::a64-pc *a*) (isa.a64::a64-pc *b*)) (= (isa.a64::a64-fpsr *a*) (isa.a64::a64-fpsr *b*))
       (= (aref (isa.a64::a64-v *a*) 2) (aref (isa.a64::a64-v *b*) 2)) (= (aref (isa.a64::a64-v *a*) 3) (aref (isa.a64::a64-v *b*) 3))))

(declaim (type u32 *cases* *under* *edge* *bad*))
(defparameter *cases* 0)
(defparameter *under* 0)
(defparameter *edge* 0)
(defparameter *bad* 0)

(defun run-case (i fpcr a b c)
  "the program I on the values A, B, C, interpreted and recompiled, counted"
  (declare (type u32 i fpcr a b c))
  (let* ((bits (aref *lane* i)) (va (operand bits a)) (vb (operand bits b)) (vc (operand bits c)))
    (declare (type u8 bits) (type (unsigned-byte 128) va vb vc))
    (begin *a* i fpcr va vb vc)
    (begin *b* i fpcr va vb vc)
    (isa.a64::a64-step *a*)
    (isa.a64::a64-step *a*)
    (rec-run *b* +end+ 2)
    (setq *cases* (+ *cases* 1))
    (when (/= (logand (isa.a64::a64-fpsr *a*) 8) 0)
      (setq *under* (+ *under* 1))
      (when (or (and (= bits 32) (= (ldb (byte 31 0) (aref (isa.a64::a64-v *a*) 3)) #x00800000))
                (and (= bits 64) (= (ldb (byte 63 0) (aref (isa.a64::a64-v *a*) 3)) #x0010000000000000)))
        (setq *edge* (+ *edge* 1))))
    (unless (same-p)
      (when (= *bad* 0)
        (say-program i) (host-write-string " fpcr ") (host-write-hex fpcr 8)
        (host-write-string " values ") (host-write-udec a) (host-write-string " ") (host-write-udec b) (host-write-string " ") (host-write-udec c)
        (host-write-string ": fpsr ") (host-write-hex (isa.a64::a64-fpsr *a*) 8) (host-write-string "/") (host-write-hex (isa.a64::a64-fpsr *b*) 8)
        (host-write-string " v3 ") (host-write-hex (ldb (byte 64 0) (aref (isa.a64::a64-v *a*) 3)) 16)
        (host-write-string "/") (host-write-hex (ldb (byte 64 0) (aref (isa.a64::a64-v *b*) 3)) 16)
        (host-newline))
      (setq *bad* (+ *bad* 1))))
  nil)

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (dotimes (i +programs+)
    (wmem-write 32 (+ +org+ (* 16 i)) (aref *word* i) :le)
    (wmem-write 32 (+ +org+ (* 16 i) 4) (aref *back* i) :le))
  (init *a*)
  (init *b*)
  (let ((all 0))
    (declare (type u32 all))
    (dotimes (i +programs+)
      (setq *cases* 0 *under* 0 *edge* 0 *bad* 0)
      (let ((native0 *rec-native*) (left0 *rec-fallback*))
        (declare (type u64 native0 left0))
        ;; FPCR's RMode in bits 22-23: to nearest, up, down, toward zero; then FZ and DN
        (dotimes (m 5)
          (dotimes (a +values+)
            (dotimes (b +values+)
              (dotimes (c (if (= (aref *vary* i) 3) +values+ 1))
                (run-case i (if (= m 4) (ash 3 24) (ash m 22)) a b c)))))
        (say-program i) (host-write-string ": ")
        (host-write-string (if (and (> *rec-native* native0) (= *rec-fallback* left0)) "native" "INTERPRETED"))
        (host-write-string ", cases ") (host-write-udec *cases*)
        (host-write-string ", underflow ") (host-write-udec *under*)
        (host-write-string ", at the least normal ") (host-write-udec *edge*)
        (host-write-string ", differ ") (host-write-udec *bad*)
        (host-newline)
        (setq all (+ all *bad*))))
    (setf (isa.a64::a64-fpsr *b*) (logxor (isa.a64::a64-fpsr *b*) 8))
    (host-write-string (if (same-p) "a changed flag: NOT SEEN" "a changed flag: seen")) (host-newline)
    (host-write-string (if (= all 0) "all the same" "SOME DIFFER")) (host-newline))
  0)
