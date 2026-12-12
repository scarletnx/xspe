;;;; prog.lisp - a Renesas RX programme evaluated and lowered to C on rxv1, rxv2, and rxv3.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs on every RX model:
;;;;   - loop summing 10..1 into r1 (= 55)
;;;;   - bsr/rts subroutine computing r5 = r1*4 + 1 = 221
;;;;   - smovf copying 4 bytes from #x3000 to #x3010
;;;;   - DSP mullo/maclo/mvfacmi computing 7*6 + 3*4 = 54 in r6
;;;;   - IEEE 754 single-precision FPU computing trunc(55.0f * 1.5f) = 82 in r7
;;;;   - halts via WAIT

(in-package :isa.rx)

(defconstant +org+ #x1000)
(defconstant +sp+ #x4000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *prog-forms*
    '((mov_ir.0 0 1)                          ; r1 = 0
      (mov_ir.0 10 2)                         ; r2 = 10
      top
      (add_mr.0 3 2 1)                        ; r1 += r2 (ld=3 -> reg)
      (sub_ir 1 2)                            ; r2 -= 1 (sets Z)
      (:bcnd.b 1 top)                         ; bne top
      ;; call sub(r1) -> r5 = r1*4 + 1 = 221
      (:bsr.w sub)
      ;; smovf 4 bytes #x3000 -> #x3010 (save r1 first via push/pop)
      (push_r 2 1)
      (:mov.l.i 1 #x3010)
      (:mov.l.i 2 #x3000)
      (mov_ir.0 4 3)
      (smovf)
      (pop 1)
      ;; DSP: 7*6 + 3*4 = 54 -> r6
      (mov_ir.0 7 8)
      (mov_ir.0 6 9)
      (mullo 8 9)
      (mov_ir.0 3 8)
      (mov_ir.0 4 9)
      (maclo 8 9)
      (mvfacmi 6)
      ;; FPU: trunc(float(55) * 1.5f) = 82 -> r7
      (itof.0 3 1 10)
      (fmul_ir 10 :trail #x00 #x00 #xC0 #x3F) ; * 1.5f
      (ftoi 3 10 7)
      (wait)
      sub
      (shll_irr.1 2 1 5)                      ; r5 = r1 << 2
      (add_irr.0 1 5)                         ; r5 += 1
      (rts))))

(defun show-reg (name v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string " ")
  (host-write-string name)
  (host-write-string "=")
  (host-write-hex v 8))

(defmacro define-cpus ()
  `(progn
     ,@(loop for m in (rx-models)
             for v = (intern (format nil "*CPU-~A*" m) :isa.rx)
             collect `(defvar ,v (make-rx))
             collect `(declaim (type rx ,v)))))
(define-cpus)

(defmacro store-bytes (m forms at)
  (let ((bs (rx-assemble m forms at)))
    `(progn ,@(loop for b in bs for a from at
                    collect `(mem-write 8 ,a ,b :le)))))

(defmacro run-models ()
  `(progn
     ,@(loop for m in (rx-models)
             collect `(let ((cpu ,(intern (format nil "*CPU-~A*" m) :isa.rx)))
                        (store-bytes ,m ,*prog-forms* ,+org+)
                        (mem-write 32 #x3000 #x12345678 :le)
                        (mem-write 32 #x3010 0 :le)
                        (,(rx-sym m 'start) cpu +org+ +sp+)
                        (let ((n (,(rx-sym m 'run) cpu 500)))
                          (host-write-string ,(format nil "~(~5A~) ran " m))
                          (host-write-dec n)
                          (host-write-string " stop ")
                          (host-write-dec (rx-stop cpu))
                          (host-write-string " exc ")
                          (host-write-dec (rx-exc cpu)))
                        (host-newline)
                        (show-reg "r1" (aref (rx-r cpu) 1))
                        (show-reg "r5" (aref (rx-r cpu) 5))
                        (show-reg "r6" (aref (rx-r cpu) 6))
                        (show-reg "r7" (aref (rx-r cpu) 7))
                        (show-reg "mem3010" (mem-read 32 #x3010 :le))
                        (host-newline)))))

(define-entry main "main" ()
  (run-models))

#-ctil (main)
