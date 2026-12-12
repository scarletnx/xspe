;;;; prog.lisp - a PA-RISC programme evaluated and lowered to C on both hppa32 and hppa64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs on every PA-RISC model:
;;;;   - countdown loop with ADDBI + delay slot: r1 = 10 + 9 + ... + 1 = 55
;;;;   - subroutine call via BL + BV (sh2add): r5 = 55 * 4 + 1 = 221
;;;;   - memory store/load + atomic LDC: r6 = #x12345678, cleared to 0 in memory
;;;;   - bit extract/deposit: r7 = #xAABB34DD
;;;;   - IEEE 754 double arithmetic (55.0 * 1.5 -> truncated int = 82): r8 = 82
;;;;   - halts via firmware HALT

(in-package :isa.hppa)

(defconstant +org+ #x1000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    '(;; r1 = 0, r2 = 10
      (:ldo 0 1 0)
      (:ldo 0 2 10)
      ;; loop: add r2 to r1 in delay slot of addbi,-1 (branch while r2 != 0, c=1 EQ with f=1 -> NE)
      top
      (add 2 1 0 0 0 1)         ; r1 = r1 + r2
      (:addbif 2 -1 1 top 1)    ; r2 = r2 - 1; if r2 != 0 goto top; nullify delay slot when falling through (disp<0)
      (:ldo 0 0 0)              ; delay slot NOP
      ;; call sub(r1) -> r5 = r1*4 + 1 = 221
      (:bl 2 sub 1)
      (:ldo 0 0 0)              ; nullified delay slot
      ;; memory store/load/ldc at #x1800
      (:ldo 0 3 #x1800)
      (:ldil 4 #x12345000)
      (:ldo 4 4 #x678)
      (st.3 3 4 0)
      (ldc.0 3 0 0 0 0 6)       ; r6 = #x12345678, mem[#x1800] = 0
      ;; extract byte #x34 from r6 and deposit into #xAABB00DD at bit 8
      (extr_imm.0 6 12 0 0 15 24)
      (:ldil 7 #xAABB0000)
      (:ldo 7 7 #x00DD)
      (dep_imm.0 7 12 0 1 8 24)
      ;; IEEE 754 double: store r1 (55) at #x1810, fldw -> fcnv_w_d -> fmpy_d(1.5) -> fcnv_t_d_w -> fstw -> ldw r8
      (:ldo 0 3 #x1810)
      (st.3 3 1 0)
      (fldw.1 3 0 0 0 4)        ; FR4L = 55
      (fcnv_w_d.0 4 4)          ; FR4 = 55.0
      (:ldo 0 3 #x1818)
      (fldd.1 3 0 0 0 0 5)      ; FR5 = 1.5
      (fmpy_d.0 4 5 6)          ; FR6 = 82.5
      (fcnv_t_d_w.0 6 6)        ; FR6L = 82
      (:ldo 0 3 #x1820)
      (fstw.1 3 0 0 0 6)
      (ld.4 3 8 0)              ; r8 = 82
      (halt)
      sub
      (add 0 1 0 2 0 5)         ; r5 = r1 << 2
      (:ldo 5 5 1)              ; r5 = r5 + 1
      (bv 2 0 1))))

(defun show-reg (name v)
  (declare (type (unsigned-byte 64) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 16))

(defmacro define-cpus ()
  `(progn
     ,@(loop for m in (hppa-models)
             for v = (intern (format nil "*CPU-~A*" m) :isa.hppa)
             collect `(defvar ,v (make-hppa))
             collect `(declaim (type hppa ,v)))))
(define-cpus)

(defmacro store-words (m forms at)
  (let ((ws (hppa-assemble m forms at)))
    `(progn ,@(loop for w in ws for a from at by 4
                    collect `(mem-write 32 ,a ,w :be)))))

(defmacro run-models ()
  `(progn
     ,@(loop for m in (hppa-models)
             collect `(let ((cpu ,(intern (format nil "*CPU-~A*" m) :isa.hppa)))
                        (store-words ,m ,*prog-forms* ,+org+)
                        (mem-write 64 #x1818 #x3FF8000000000000 :be) ; 1.5d0
                        (,(hppa-sym m 'start) cpu +org+)
                        (let ((n (,(hppa-sym m 'run) cpu 500)))
                          (host-write-string ,(format nil "~(~6A~) ran " m))
                          (host-write-dec n)
                          (host-write-string " stop ")
                          (host-write-dec (hppa-stop cpu))
                          (host-write-string " exc ")
                          (host-write-dec (hppa-exc cpu)))
                        (host-newline)
                        (show-reg "r1" (aref (hppa-gr cpu) 1))
                        (show-reg "r5" (aref (hppa-gr cpu) 5))
                        (show-reg "r6" (aref (hppa-gr cpu) 6))
                        (show-reg "r7" (aref (hppa-gr cpu) 7))
                        (show-reg "r8" (aref (hppa-gr cpu) 8))
                        (show-reg "mem1800" (mem-read 32 #x1800 :be))
                        (host-newline)))))

(define-entry main "main" ()
  (run-models))

#-ctil (main)
