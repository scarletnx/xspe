;;;; exec.lisp - SUBLEQ as a guest: per model the executor, decoder, fetch, step and run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Per model M (DEFINE-SUBLEQ-CPU), each with M's ISA in scope:
;;;;
;;;;   (M-fetch pc)          the instruction's word at PC: A, and B above it
;;;;   (M-execute cpu word)  the instruction (sem.lisp), decoded
;;;;   (M-decode word)       its index, 0: every word is the instruction
;;;;   (M-step cpu)          one step
;;;;   (M-run cpu max)       steps until an exception is pending or MAX
;;;;                         instructions ran -> the instructions that ran
;;;;
;;;; A step at a negative pc is the halt ([MK2011] section 2: "Jump to a
;;;; negative address halts the program"): +exc-halt+, the pc kept, and no
;;;; instruction runs. A pc whose three cells are not all in the memory is
;;;; an address error (:fetch). Else npc is pc + 3, the instruction runs (a
;;;; taken branch writes npc), and npc moves to pc.

(in-package :isa.subleq)

(defmacro define-subleq-cpu (m)
  (let* ((isa (subleq-model-isa m)) (w (subleq-model-value m :word))
         (execute (subleq-sym m 'execute)) (decode (subleq-sym m 'decode))
         (fetch (subleq-sym m 'fetch)) (step (subleq-sym m 'step)) (run (subleq-sym m 'run)))
    `(progn
       (define-executor ,execute ,isa)
       (define-decoder ,decode ,isa)
       (defun ,fetch (pc)
         ,(format nil "the word of the instruction at PC for ~(~A~): A, B above it" m)
         (declare (type (unsigned-byte 64) pc))
         (with-isa (,isa)
           (the (unsigned-byte ,(* 2 w)) (logior (cell pc) (ash (cell (1+ pc)) ,w)))))
       (defun ,step (cpu)
         (declare (type subleq cpu))
         (with-isa (,isa)
           (let ((pc (subleq-pc cpu)))
             (cond ((negative-p pc) (raise :breakpoint))
                   ((not (cell-ok-p (+ pc 2))) (raise :address-error :address pc :access :fetch))
                   (t (step-begin)
                      (,execute cpu (,fetch pc))
                      (when (= (subleq-exc cpu) +exc-none+)
                        (step-end))))))
         nil)
       (defun ,run (cpu max)
         (declare (type subleq cpu) (type (unsigned-byte 64) max))
         (let ((n 0))
           (declare (type (unsigned-byte 64) n))
           (loop
             (when (or (/= (subleq-exc cpu) +exc-none+) (>= n max)) (return n))
             (,step cpu)
             (when (= (subleq-exc cpu) +exc-none+) (setq n (1+ n)))))))))

(defmacro define-subleq-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-subleq-cpu ,m)) (subleq-models))))
(define-subleq-cpus)

(defun subleq-halted-p (cpu)
  "did the program halt: a jump to a negative address"
  (declare (type subleq cpu))
  (= (subleq-exc cpu) +exc-halt+))
