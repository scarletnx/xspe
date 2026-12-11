;; RV64G program exercising I, M, A, F, D, Zicsr and Zifencei:
;; evaluated by ctil --eval (rv64g_prog) and lowered to C (lower_rv64g).
(in-package :isa.rv64)

(defconstant +org+ #x1000)

(defparameter *prog*
  (coerce (rv64-assemble
           '((addi 1 0 12)             ; x1 = 12
             (addi 2 0 5)              ; x2 = 5
             (mul 3 1 2)               ; x3 = 60
             (div 4 3 2)               ; x4 = 12
             (rem 5 1 2)               ; x5 = 2
             (addi 6 0 #x200)
             (slli 6 6 4)              ; x6 = #x2000
             (sd 3 0 6)                ; mem[#x2000] = 60
             (amoadd.d 7 5 6 0 0)      ; x7 = 60, mem[#x2000] = 62
             (ld 8 0 6)                ; x8 = 62
             (fcvt.d.l 1 3 0)          ; f1 = 60.0d
             (fcvt.d.l 2 2 0)          ; f2 = 5.0d
             (fdiv.d 3 1 2 0)          ; f3 = 12.0d
             (fcvt.l.d 9 3 0)          ; x9 = 12
             (csrrwi 10 3 #x15)        ; fcsr = #x15 (NV|OF|NX)
             (csrrs 11 3 0)            ; x11 = #x15
             (fence.i))
           +org+)
          '(simple-array (unsigned-byte 32) (*))))

(defvar *cpu* (make-rv64))
(declaim (type rv64 *cpu*))

(defun put-reg (r)
  (host-write-char 120)
  (host-write-dec r)
  (host-write-char 32)
  (host-write-hex (aref (rv64-x *cpu*) r) 16)
  (host-write-char 10))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (rv-store 32 (+ +org+ (* i 4)) (aref *prog* i)))
    (setf (rv64-pc cpu) +org+)
    (let ((n (rv64-run cpu (+ +org+ (* 4 (length *prog*))) 1000)))
      (host-write-dec n)
      (host-write-char 32)
      (host-write-dec (rv64-exc cpu))
      (host-write-char 10)
      (put-reg 3)
      (put-reg 4)
      (put-reg 5)
      (put-reg 7)
      (put-reg 8)
      (put-reg 9)
      (put-reg 11))))
