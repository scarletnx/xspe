;;;; exec.lisp - Am29000/Am29050 per-model executor, decoder, delayed-branch step and run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

(defmacro define-a29k-cpu (m)
  (let* ((isa (amd29k-model-isa m))
         (missing (let ((have (mapcar #'insn-name (isa-insn-list isa))))
                    (remove-if (lambda (e) (member (ae-name e) have)) (a29k-encodings m))))
         (execute (a29k-sym m 'execute))
         (decode  (a29k-sym m 'decode))
         (illegal (a29k-sym m 'illegal))
         (step    (a29k-sym m 'step))
         (run     (a29k-sym m 'run)))
    (when missing
      (error "amd29k (~A): encodings without semantics: ~S" m (mapcar #'ae-name missing)))
    `(progn
       (defun ,illegal (cpu insn)
         (declare (type a29k-cpu cpu) (type (unsigned-byte 32) insn) (ignorable insn))
         (a29k-raise-trap cpu +trap-illegal+))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defun ,step (cpu)
         (declare (type a29k-cpu cpu))
         (if (/= (a29k-stop cpu) 0)
             0
             (let* ((pc (a29k-pc cpu))
                    (word (a29k-r32 cpu pc))
                    (had-delay (a29k-dpend cpu))
                    (delay-tgt (a29k-dtgt cpu)))
               ;; Default next PC: delayed target if executing a delay slot, else pc+4
               (setf (a29k-dpend cpu) 0
                     (a29k-npc cpu) (if (/= had-delay 0) delay-tgt (m32 (+ pc 4)))
                     (aref (a29k-sr cpu) +sr-pc2+) (aref (a29k-sr cpu) +sr-pc1+)
                     (aref (a29k-sr cpu) +sr-pc1+) pc
                     (aref (a29k-sr cpu) +sr-pc0+) (a29k-npc cpu))
               (,execute cpu word)
               (when (= (a29k-stop cpu) 0)
                 (setf (a29k-pc cpu) (a29k-npc cpu)))
               1)))
       (defun ,run (cpu n)
         (declare (type a29k-cpu cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (= (a29k-stop cpu) 0))
                 do (,step cpu)
                    (setq k (+ k 1)))
           k)))))

(defmacro define-a29k-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-a29k-cpu ,m)) (amd29k-models))))
(define-a29k-cpus)
