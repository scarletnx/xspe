;;;; prog.lisp - an H8/300 program assembled by h8300-assemble, run by every model (evaluated and lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sums 1..10 = 55 in R1, multiplies 55 * 7 = 385 in R2 via MULXU.B, calls a
;;;; subroutine with BSR/RTS that adds 15 (R2 = 400 = 0x0190), stores/reloads
;;;; via memory into R3, then executes SLEEP. Every model produces the same R0-R3.

(in-package :isa.h8300)

(defconstant +org+ #x1000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    '((mov.w.i16.rd16 0 :w16 10)        ; R0 = 10
      (mov.w.i16.rd16 1 :w16 0)         ; R1 = 0
      top
      (add.w.rs16.rd16 0 1)             ; R1 += R0
      (subs.k.rdp 0 0 0)                ; R0 -= 1 (subs #1, R0)
      (cmp.b.i8.rd8 8 0)                ; cmp.b #0, R0L
      (bne.r8 :rel8 top)                ; loop while R0L != 0
      (mov.w.rs16.rd16 1 2)             ; R2 = 55
      (mov.b.i8.rd8 11 7)               ; R3L = 7
      (mulxu.b.rs8.rd16 11 2)           ; R2 = 55 * 7 = 385
      (bsr.r8 :rel8 add15)
      (mov.w.i16.rd16 4 :w16 #x3000)
      (mov.w.rs16.ind 4 2)              ; @0x3000 = R2 (400)
      (mov.w.ind.rd16 4 3)              ; R3 = @0x3000
      (sleep)
      add15
      (mov.w.i16.rd16 5 :w16 15)
      (add.w.rs16.rd16 5 2)             ; R2 += 15 = 400 (0x0190)
      (rts))))

(defun show-reg (name v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 4))

(defmacro define-cpus ()
  `(progn
     ,@(loop for m in (h8300-models)
             for v = (intern (format nil "*CPU-~A*" m) :isa.h8300)
             collect `(defvar ,v (make-h8-cpu))
             collect `(declaim (type h8-cpu ,v)))))
(define-cpus)

(defmacro store-bytes (m forms at)
  (let ((bs (h8300-assemble m forms at)))
    `(progn ,@(loop for b in bs for a from at
                    collect `(mem-write 8 ,a ,b :be)))))

(defmacro run-models ()
  `(progn
     ,@(loop for m in (h8300-models)
             collect `(let ((cpu ,(intern (format nil "*CPU-~A*" m) :isa.h8300)))
                        (store-bytes ,m ,*prog-forms* ,+org+)
                        (,(h8-sym m 'start) cpu +org+ #x7F00)
                        (let ((n (,(h8-sym m 'run) cpu 100)))
                          (host-write-string ,(format nil "~(~6A~) ran " m))
                          (host-write-dec n)
                          (host-write-string " stop ")
                          (host-write-dec (h8-stop cpu)))
                        (dotimes (r 4)
                          (show-reg "r" (ldb (byte 16 0) (aref (h8-er cpu) r))))
                        (show-reg "sp" (ldb (byte 16 0) (aref (h8-er cpu) 7)))
                        (host-newline)))))

(define-entry main "main" ()
  (run-models))

#-ctil (main)
