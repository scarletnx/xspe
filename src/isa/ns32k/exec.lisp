;;;; exec.lisp - NS32000 per-model executor, decoder, step and run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ns32k)

(defmacro define-ns32k-cpu (m)
  (let* ((isa (ns32k-model-isa m))
         (missing (let ((have (mapcar #'insn-name (isa-insn-list isa))))
                    (remove-if (lambda (e) (member (ne-name e) have)) (ns32k-encodings m))))
         (execute (ns32k-sym m 'execute))
         (decode  (ns32k-sym m 'decode))
         (illegal (ns32k-sym m 'illegal))
         (step    (ns32k-sym m 'step))
         (run     (ns32k-sym m 'run)))
    (when missing
      (error "ns32k (~A): encodings without semantics: ~S" m (mapcar #'ne-name missing)))
    `(progn
       (defun ,illegal (cpu insn)
         (declare (type ns32k-cpu cpu) (type (unsigned-byte 32) insn) (ignorable insn))
         (ns32k-raise cpu +exc-illegal+))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defun ,step (cpu)
         (declare (type ns32k-cpu cpu))
         (if (/= (ns32k-stop cpu) 0)
             0
             (let* ((pc (ns32k-pc cpu))
                    (b0 (ns32k-r8 cpu pc))
                    (b1 (ns32k-r8 cpu (n32 (+ pc 1))))
                    (b2 (ns32k-r8 cpu (n32 (+ pc 2))))
                    (w24 (logior (the (unsigned-byte 32) b0)
                                 (ash (the (unsigned-byte 32) b1) 8)
                                 (ash (the (unsigned-byte 32) b2) 16))))
               (setf (ns32k-exc cpu) 0
                     (ns32k-npc cpu) pc)
               (,execute cpu w24)
               (let ((code (ns32k-exc cpu)))
                 (if (= code 0)
                     (setf (ns32k-pc cpu) (ns32k-npc cpu))
                     (ns32k-deliver-exc cpu code)))
               1)))
       (defun ,run (cpu n)
         "execute up to N instructions; return count executed"
         (declare (type ns32k-cpu cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (= (ns32k-stop cpu) 0))
                 do (,step cpu)
                    (setq k (+ k 1)))
           k)))))

(defmacro define-ns32k-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-ns32k-cpu ,m)) (ns32k-models))))
(define-ns32k-cpus)
