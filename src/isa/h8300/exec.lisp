;;;; exec.lisp - the H8/300 family guest role: per-model executor, decoder, step, run and start.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; stop: 0 running, 1 SLEEP waiting for interrupt, 2 halted (illegal/bpt), 3 refused (h8-refused).

(in-package :isa.h8300)

(defmacro define-h8300-cpu (m)
  (let* ((isa (h8300-model-isa m))
         (missing (let ((have (mapcar #'insn-name (isa-insn-list isa))))
                    (remove-if (lambda (e) (member (first e) have)) (h8300-encodings m))))
         (execute (h8-sym m 'execute))
         (decode (h8-sym m 'decode))
         (illegal (h8-sym m 'illegal))
         (run (h8-sym m 'run)))
    `(progn
       ;; any encoding without semantics yet (H8SX prefix-matrix forms): refused cleanly
       ,@(mapcar (lambda (e)
                   `(definsn ,isa ,(first e) ,(second e) (:doc "not described yet: refused")
                      (block h8-sem (refuse +refused-undescribed+) 0)))
                 missing)
       (defun ,illegal (cpu insn)
         (declare (type h8-cpu cpu) (type (unsigned-byte 32) insn) (ignorable insn))
         (with-isa (,isa)
           (block h8-sem (raise :illegal) 0)))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defh8fn-1 ,m step ()
         (cond
           ((>= (h8-stop cpu) 2) 0)
           ((= (mcall interrupt) 1) 0)
           ((= (h8-stop cpu) 1) 0)
           (t
            (let* ((pc (addr-mask (h8-pc cpu)))
                   (w0 (mcall rd16 pc))
                   (w1 (mcall rd16 (addr-mask (+ pc 2))))
                   (word (logior (ash (the (unsigned-byte 32) w0) 16) (the (unsigned-byte 32) w1))))
              (step-begin 2)
              (setf (h8-npc cpu) (addr-mask (+ pc 2)))
              (,execute cpu word)
              (let ((code (h8-exc cpu)))
                (cond
                  ((= code 0) (step-end))
                  ((= code +exc-refused+) (setf (h8-stop cpu) 3))
                  (t (setf (h8-exc cpu) 0)
                     (mcall exception code))))))))
       (defun ,run (cpu n)
         "run up to N steps; -> steps executed"
         (declare (type h8-cpu cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (< (h8-stop cpu) 2))
                 do (,(h8-sym m 'step) cpu) (setq k (+ k 1)))
           k)))))

(defmacro define-h8300-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-h8300-cpu ,m)) (h8300-models))))
(define-h8300-cpus)

(defh8fn start ((pc (unsigned-byte 32)) (sp (unsigned-byte 32)))
  (dotimes (i 8) (set-reg er i 0))
  (set-reg ccr 0)
  (set-reg exr 0)
  (set-reg mach 0)
  (set-reg macl 0)
  (set-reg vbr 0)
  (set-reg sbr #xFFFFFF00)
  (setf (h8-exc cpu) 0 (h8-stop cpu) 0 (h8-refused cpu) 0 (h8-irq cpu) 0 (h8-ivec cpu) 0)
  (mcall set-rp 7 (addr-mask sp))
  (let ((entry (addr-mask pc)))
    (setf (h8-pc cpu) entry (h8-npc cpu) entry))
  0)
