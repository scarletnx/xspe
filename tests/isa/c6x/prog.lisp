;;;; prog.lisp - TI C6x multi-model program (evaluated and lowered to C99 by lower_c6x).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs a predicated sum-of-1..10 loop (result 55 = #x37) on c62x/c64x/c64xp,
;;;; a C64x SIMD dot-product kernel on c64x/c64xp, and a C67x/C674x IEEE 754
;;;; floating-point kernel on c67x/c674x.

(in-package :isa.c6x)

(defvar *cpu* (make-c6x-cpu))
(declaim (type c6x-cpu *cpu*))

(defun w32 (cpu addr val)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) addr val))
  (c6x-mem-w32 cpu addr val)
  0)

;; Predicated loop: sum(1..10) = 55 (#x37) in A2 (uses B1 as loop counter, [B1] B loop)
;;   #x100: mvk.S1  0, A2
;;   #x104: mvk.S2  10, B1
;;   #x108: add.L1X A2, B1, A2      ; A2 += B1
;;   #x10C: || add.S2  -1, B1, B1   ; B1 -= 1: the packet reads B1 before
;;   #x110: [B1] b.S1 #x108         ; PFC=#x100, offset=(#x108-#x100)/4 = 2
;;   #x114: nop 5                   ; the delay slots
;;   #x118: idle
(defmacro load-sum10 (cpu)
  `(progn
     (w32 ,cpu #x100 ,(c6x-encode :c62x 'mvk.s :s 0 :dst 2 :cst 0))
     (w32 ,cpu #x104 ,(c6x-encode :c62x 'mvk.s :s 1 :dst 1 :cst 10))
     (w32 ,cpu #x108 ,(c6x-encode :c62x 'add.l_si_xsi_si :s 0 :x 1 :dst 2 :src1 2 :src2 1 :p 1))
     (w32 ,cpu #x10C ,(c6x-encode :c62x 'add.s_s5_xsi_si :s 1 :x 0 :dst 1 :src1 31 :src2 1))
     (w32 ,cpu #x110 ,(c6x-encode :c62x 'b.s :creg 2 :z 0 :s 0 :cst 2))
     (w32 ,cpu #x114 ,(c6x-encode :c62x 'nop.nfu :op 4))
     (w32 ,cpu #x118 ,(c6x-encode :c62x 'idle.nfu))))

;; C64x SIMD dotp2 kernel: (3*7 + 4*8) = 53 (#x35); IDLE lets the product arrive
(defmacro load-c64x-simd (cpu)
  `(progn
     (w32 ,cpu #x100 ,(c6x-encode :c64x 'dotp2.m_s2_xs2_si :s 0 :x 0 :dst 3 :src1 1 :src2 2))
     (w32 ,cpu #x104 ,(c6x-encode :c64x 'idle.nfu))))

;; C67x/C674x IEEE 754 float kernel: (2.0f * 3.5f + 5.0f) = 12.0f -> int 12 (#x0C);
;; each result has three delay slots
(defmacro load-c67x-fpu (cpu)
  `(progn
     (w32 ,cpu #x100 ,(c6x-encode :c67x 'mpysp.m :s 0 :x 0 :dst 3 :src1 0 :src2 1))
     (w32 ,cpu #x104 ,(c6x-encode :c67x 'nop.nfu :op 2))
     (w32 ,cpu #x108 ,(c6x-encode :c67x 'addsp.l :s 0 :x 0 :dst 4 :src1 3 :src2 2))
     (w32 ,cpu #x10C ,(c6x-encode :c67x 'nop.nfu :op 2))
     (w32 ,cpu #x110 ,(c6x-encode :c67x 'sptrunc.l :s 0 :x 0 :dst 5 :src2 4))
     (w32 ,cpu #x114 ,(c6x-encode :c67x 'idle.nfu))))

(defun show-val (label v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string label)
  (host-write-hex v 8)
  (host-newline)
  0)

(defun run-c62x-sum ()
  (c62x-start *cpu* #x100 #x800)
  (load-sum10 *cpu*)
  (c62x-run *cpu* 200)
  (show-val "c62x.sum=" (aref (c6x-a *cpu*) 2))
  0)

(defun run-c64x-dotp ()
  (c64x-start *cpu* #x100 #x800)
  (setf (aref (c6x-a *cpu*) 1) #x00040003   ; (4, 3)
        (aref (c6x-a *cpu*) 2) #x00080007)  ; (8, 7)
  (load-c64x-simd *cpu*)
  (c64x-run *cpu* 20)
  (show-val "c64x.dotp2=" (aref (c6x-a *cpu*) 3))
  0)

(defun run-c64xp-sum ()
  (c64xp-start *cpu* #x100 #x800)
  (load-sum10 *cpu*)
  (c64xp-run *cpu* 200)
  (show-val "c64xp.sum=" (aref (c6x-a *cpu*) 2))
  0)

(defun run-c67x-fpu ()
  (c67x-start *cpu* #x100 #x800)
  (setf (aref (c6x-a *cpu*) 0) #x40000000   ; 2.0f
        (aref (c6x-a *cpu*) 1) #x40600000   ; 3.5f
        (aref (c6x-a *cpu*) 2) #x40A00000)  ; 5.0f
  (load-c67x-fpu *cpu*)
  (c67x-run *cpu* 20)
  (show-val "c67x.fpu=" (aref (c6x-a *cpu*) 5))
  0)

(defun run-c674x-fpu ()
  (c674x-start *cpu* #x100 #x800)
  (setf (aref (c6x-a *cpu*) 0) #x40000000   ; 2.0f
        (aref (c6x-a *cpu*) 1) #x40600000   ; 3.5f
        (aref (c6x-a *cpu*) 2) #x40A00000)  ; 5.0f
  (load-c67x-fpu *cpu*)
  (c674x-run *cpu* 20)
  (show-val "c674x.fpu=" (aref (c6x-a *cpu*) 5))
  0)

(define-entry main "main" ()
  (run-c62x-sum)
  (run-c64x-dotp)
  (run-c64xp-sum)
  (run-c67x-fpu)
  (run-c674x-fpu)
  0)
