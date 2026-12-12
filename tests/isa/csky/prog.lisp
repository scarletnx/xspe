;;;; prog.lisp - C-SKY multi-model program (evaluated and lowered to C99 by lower_csky).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs an iterative Fibonacci program on ABIv1 (ck610) and ABIv2 (ck801, ck803),
;;;; plus IEEE 754 FPU kernels on ck810 (FPUv2) and ck860 (FPUv3).

(in-package :isa.csky)

(defvar *cpu* (make-csky-cpu))
(declaim (type csky-cpu *cpu*))

(defun write-hword (cpu addr hw)
  (declare (type csky-cpu cpu) (type (unsigned-byte 32) addr hw))
  (csky-mem-w16 cpu addr hw)
  0)

(defun write-word32 (cpu addr w)
  (declare (type csky-cpu cpu) (type (unsigned-byte 32) addr w))
  (csky-mem-w16 cpu addr (ldb (byte 16 16) w))
  (csky-mem-w16 cpu (+ addr 2) (ldb (byte 16 0) w))
  0)

(defmacro load-v1-fib (cpu)
  `(progn
     (write-hword ,cpu #x100 ,(csky-asm-hword :ck610 'v1.movi :o0 2 :o1 0))
     (write-hword ,cpu #x102 ,(csky-asm-hword :ck610 'v1.movi :o0 3 :o1 1))
     (write-hword ,cpu #x104 ,(csky-asm-hword :ck610 'v1.movi :o0 4 :o1 10))
     (write-hword ,cpu #x106 ,(csky-asm-hword :ck610 'v1.mov  :o0 5 :o1 2))
     (write-hword ,cpu #x108 ,(csky-asm-hword :ck610 'v1.addu :o0 5 :o1 3))
     (write-hword ,cpu #x10A ,(csky-asm-hword :ck610 'v1.mov  :o0 2 :o1 3))
     (write-hword ,cpu #x10C ,(csky-asm-hword :ck610 'v1.mov  :o0 3 :o1 5))
     (write-hword ,cpu #x10E ,(csky-asm-hword :ck610 'v1.decne :o0 4))
     ;; pc=#x110 -> base=#x112, target=#x106 -> disp=-12 -> off11=-6 (#x7FA)
     (write-hword ,cpu #x110 ,(csky-asm-hword :ck610 'v1.bt :o0 #x7FA))
     (write-hword ,cpu #x112 ,(csky-asm-hword :ck610 'v1.stop))))

(defmacro load-v2-fib (cpu)
  `(progn
     (write-hword ,cpu #x100 ,(csky-asm-hword :ck801 'movi.16 :o0 0 :o1 0))
     (write-hword ,cpu #x102 ,(csky-asm-hword :ck801 'movi.16 :o0 1 :o1 1))
     (write-hword ,cpu #x104 ,(csky-asm-hword :ck801 'movi.16 :o0 2 :o1 10))
     (write-hword ,cpu #x106 ,(csky-asm-hword :ck801 'addu.16.2 :o0 3 :o1 0 :o2 1))
     (write-hword ,cpu #x108 ,(csky-asm-hword :ck801 'mov.16 :o0 0 :o1 1))
     (write-hword ,cpu #x10A ,(csky-asm-hword :ck801 'mov.16 :o0 1 :o1 3))
     (write-hword ,cpu #x10C ,(csky-asm-hword :ck801 'subi.16 :o0 2 :o1 0))
     (write-hword ,cpu #x10E ,(csky-asm-hword :ck801 'cmpnei.16 :o0 2 :o1 0))
     ;; pc=#x110, target=#x106 -> disp=-10 -> off10=-5 (#x3FB)
     (write-hword ,cpu #x110 ,(csky-asm-hword :ck801 'bt.16 :o0 #x3FB))
     (write-word32 ,cpu #x112 ,(second (csky-asm-word :ck801 'stop.32)))))

(defmacro load-ck810-fpu (cpu)
  `(progn
     (write-word32 ,cpu #x100 ,(second (csky-asm-word :ck810 'fmacs.32 :o0 0 :o1 1 :o2 2)))
     (write-word32 ,cpu #x104 ,(second (csky-asm-word :ck810 'fstosi.rz.32 :o0 3 :o1 0)))
     (write-word32 ,cpu #x108 ,(second (csky-asm-word :ck810 'fmfvrl.32 :o0 0 :o1 3)))
     (write-word32 ,cpu #x10C ,(second (csky-asm-word :ck810 'stop.32)))))

(defmacro load-ck860-fpu (cpu)
  `(progn
     (write-word32 ,cpu #x100 ,(second (csky-asm-word :ck860 'fadd.64.32 :o0 19 :o1 16 :o2 17)))
     (write-word32 ,cpu #x104 ,(second (csky-asm-word :ck860 'fmul.64.32 :o0 20 :o1 19 :o2 18)))
     (write-word32 ,cpu #x108 ,(second (csky-asm-word :ck860 'fftoi.f64.s32.rz.32 :o0 21 :o1 20)))
     (write-word32 ,cpu #x10C ,(second (csky-asm-word :ck860 'fmfvr.32.1.32 :o0 0 :o1 21)))
     (write-word32 ,cpu #x110 ,(second (csky-asm-word :ck860 'stop.32)))))

(defun show-val (label v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string label)
  (host-write-hex v 8)
  (host-newline)
  0)

(defun run-ck610-fib ()
  (ck610-start *cpu* #x100 #x800)
  (load-v1-fib *cpu*)
  (ck610-run *cpu* 200)
  (show-val "ck610.fib=" (aref (csky-r *cpu*) 2))
  0)

(defun run-ck801-fib ()
  (ck801-start *cpu* #x100 #x800)
  (load-v2-fib *cpu*)
  (ck801-run *cpu* 200)
  (show-val "ck801.fib=" (aref (csky-r *cpu*) 0))
  0)

(defun run-ck803-fib ()
  (ck803-start *cpu* #x100 #x800)
  (load-v2-fib *cpu*)
  (ck803-run *cpu* 200)
  (show-val "ck803.fib=" (aref (csky-r *cpu*) 0))
  0)

(defun run-ck810-fpu ()
  (ck810-start *cpu* #x100 #x800)
  (setf (aref (csky-fr *cpu*) 0) #x40800000
        (aref (csky-fr *cpu*) 1) #x40000000
        (aref (csky-fr *cpu*) 2) #x40400000)
  (load-ck810-fpu *cpu*)
  (ck810-run *cpu* 20)
  (show-val "ck810.fpu=" (aref (csky-r *cpu*) 0))
  0)

(defun run-ck860-fpu ()
  (ck860-start *cpu* #x100 #x800)
  (setf (aref (csky-fr *cpu*) 16) #x4004000000000000
        (aref (csky-fr *cpu*) 17) #x3FF8000000000000
        (aref (csky-fr *cpu*) 18) #x4008000000000000)
  (load-ck860-fpu *cpu*)
  (ck860-run *cpu* 20)
  (show-val "ck860.fpu=" (aref (csky-r *cpu*) 0))
  0)

(define-entry main "main" ()
  (run-ck610-fib)
  (run-ck801-fib)
  (run-ck803-fib)
  (run-ck810-fpu)
  (run-ck860-fpu)
  0)
