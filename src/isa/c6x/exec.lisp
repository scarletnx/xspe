;;;; exec.lisp - per-model TI C6x executors, decoders, step and run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each 32-bit instruction word is fetched little-endian at PC (4-byte aligned).
;;;; Bit 0 (p-bit) marks parallel execute packets: when p = 1, the following
;;;; instruction belongs to the same execute packet; step runs instructions
;;;; sequentially and commits branches at packet end. Any encoding in
;;;; gen/opcodes.lisp without explicit semantics refuses with +refused-undescribed+.

(in-package :isa.c6x)

(defmacro define-c6x-cpu (m)
  (let* ((isa (c6x-model-isa m))
         (missing (let ((have (mapcar #'insn-name (isa-insn-list isa))))
                    (remove-if (lambda (e) (member (first e) have)) (c6x-encodings m))))
         (execute (c6x-sym m 'execute))
         (decode  (c6x-sym m 'decode))
         (illegal (c6x-sym m 'illegal))
         (step    (c6x-sym m 'step))
         (run     (c6x-sym m 'run)))
    `(progn
       ,@(mapcar (lambda (e)
                   `(definsn ,isa ,(first e) ,(second e) (:doc "not described yet: refused")
                      (block c6x-sem (refuse +refused-undescribed+) 0)))
                 missing)
       (defun ,illegal (cpu insn)
         (declare (type c6x-cpu cpu) (type (unsigned-byte 32) insn) (ignorable insn))
         (with-isa (,isa)
           (block c6x-sem (raise :illegal) 0)))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defun ,step (cpu)
         (declare (type c6x-cpu cpu))
         (with-isa (,isa)
           (block c6x-sem
             (when (/= (c6x-stop cpu) 0) (return-from c6x-sem 0))
             (let ((pc (c6x-pc cpu)))
               (if (/= (logand pc 3) 0)
                   (setf (c6x-exc cpu) +exc-misaligned+)
                   (let ((word (c6x-mem-r32 cpu pc)))
                     (,execute cpu word))))
             (let ((code (c6x-exc cpu)))
               (cond
                 ((= code 0) (setf (c6x-pc cpu) (c6x-npc cpu)))
                 ((= code +exc-refused+) (setf (c6x-stop cpu) 3))
                 (t (setf (c6x-exc cpu) 0)
                    (mcall take-exception code))))
             0)))
       (defun ,run (cpu n)
         "Run up to N instructions, stopping early on IDLE or refusal; returns steps executed."
         (declare (type c6x-cpu cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (= (c6x-stop cpu) 0)) do
             (,step cpu)
             (setq k (+ k 1)))
           k)))))

(defmacro define-c6x-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-c6x-cpu ,m)) (c6x-models))))
(define-c6x-cpus)
