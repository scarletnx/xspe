;;;; exec.lisp - per-model TI C6x executors, decoders, step and run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A step is one cycle [TIC6X-CPU] chapter 4: a branch whose delay slots are over takes
;;;; effect; then an interrupt, a cycle of a multicycle NOP, or the next execute packet; then
;;;; the writes of the cycle. An encoding of gen/opcodes.lisp without semantics refuses with
;;;; +refused-undescribed+. STOP is 1 in IDLE once the pipeline is empty, 2 after an exception
;;;; that has no defined effect (its code stays in EXC) and 3 after a refusal.

(in-package :isa.c6x)

(defmacro define-c6x-cpu (m)
  (let* ((isa (c6x-model-isa m))
         (missing (let ((have (mapcar #'insn-name (isa-insn-list isa))))
                    (remove-if (lambda (e) (member (first e) have)) (c6x-encodings m))))
         (execute (c6x-sym m 'execute))
         (decode  (c6x-sym m 'decode))
         (illegal (c6x-sym m 'illegal))
         (issue   (c6x-sym m 'issue))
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
       (defun ,issue (cpu word flags)
         "Execute WORD in this cycle."
         (declare (type c6x-cpu cpu) (type (unsigned-byte 32) word flags))
         (with-isa (,isa)
           (setf (c6x-exc cpu) 0 (c6x-lag cpu) 0
                 (c6x-half cpu) (logand flags +pk-half+)
                 (c6x-prot cpu) (if (/= (logand flags +pk-prot+) 0) 1 0))
           (if (/= (logand flags +pk-bad+) 0) (,illegal cpu word) (,execute cpu word))
           (when (and (/= (c6x-lag cpu) 0) (= (c6x-late cpu) 0)) (c6x-later cpu word (c6x-lag cpu)))
           (let ((code (c6x-exc cpu)))
             (cond ((= code 0) nil)
                   ((= code +exc-refused+) (setf (c6x-stop cpu) 3))
                   (t (mcall note-exception code))))
           0))
       (defun ,step (cpu)
         "Run one cycle."
         (declare (type c6x-cpu cpu))
         (with-isa (,isa)
           (block c6x-sem
             (when (and (= (c6x-stop cpu) 1) (/= (mcall pending-interrupt) 0)) (setf (c6x-stop cpu) 0))
             (when (/= (c6x-stop cpu) 0) (return-from c6x-sem 0))
             (let* ((slot (logand (c6x-cycle cpu) 7)) (kind (aref (c6x-br-on cpu) slot)))
               (when (/= kind 0)
                 (setf (aref (c6x-br-on cpu) slot) 0
                       (c6x-pc cpu) (aref (c6x-br-pc cpu) slot)
                       (c6x-stall cpu) 0 (c6x-idle cpu) 0)
                 (mcall return-context kind)))
             ;; The later halves of double-precision instructions.
             (let ((slot (logand (c6x-cycle cpu) 3)) (k 0))
               (declare (type (unsigned-byte 32) k))
               (setf (c6x-late cpu) 1)
               (loop while (< k (aref (c6x-lq-n cpu) slot)) do
                 (setf (c6x-lat0 cpu) (aref (c6x-lq-lat0 cpu) (+ (* slot 8) k))
                       (c6x-lat1 cpu) (aref (c6x-lq-lat1 cpu) (+ (* slot 8) k)))
                 (,issue cpu (aref (c6x-lq-word cpu) (+ (* slot 8) k)) 0)
                 (setq k (+ k 1)))
               (setf (c6x-late cpu) 0 (aref (c6x-lq-n cpu) slot) 0))
             (let ((m (mcall pending-interrupt)) (k 0))
               (declare (type (unsigned-byte 32) k))
               (when (/= m 0) (mcall take-interrupt m))
               (cond
                 ((/= (c6x-stall cpu) 0) (setf (c6x-stall cpu) (- (c6x-stall cpu) 1)))
                 ((/= (c6x-idle cpu) 0) nil)
                 (t
                  (mcall fetch-packet)
                  (loop while (< k (c6x-pk-n cpu)) do
                    (setf (c6x-pc cpu) (aref (c6x-pk-pc cpu) k))
                    (,issue cpu (aref (c6x-pk-word cpu) k) (aref (c6x-pk-flag cpu) k))
                    ;; A refusal leaves the state as it is, with the pc at the instruction.
                    (when (= (c6x-stop cpu) 3) (return-from c6x-sem 0))
                    (setq k (+ k 1)))
                  (setf (c6x-pc cpu) (c6x-npc cpu)))))
             (mcall commit)
             (mcall take-exception)
             (when (and (/= (c6x-idle cpu) 0) (= (c6x-left cpu) 0) (= (c6x-br-left cpu) 0) (= (c6x-stop cpu) 0))
               (setf (c6x-stop cpu) 1))
             0)))
       (defun ,run (cpu n)
         "Run up to N cycles, stopping early on IDLE, a stop or a refusal; returns the cycles run."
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
