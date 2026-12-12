;;;; exec.lisp - the PA-RISC guest role: per-model executor, decoder, step, run, and start.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Per model M (hppa32, hppa64):
;;;;   M-EXECUTE (cpu insn)  decode and run one 32-bit instruction word
;;;;   M-DECODE  (insn)      instruction index in definition order, or -1
;;;;   M-STEP    (cpu)       one architectural step (including PSW.N nullification and IAQ advance)
;;;;   M-RUN     (cpu n)     up to N steps, stopping on exception or stop /= 0
;;;;   M-START   (cpu pc)    reset run state and start IAQ at PC, PC+4 (with PSW.W=1 on hppa64 if wide)

(in-package :isa.hppa)

(defmacro define-hppa-cpu (m)
  (let* ((isa (hppa-model-isa m))
         (missing (let ((have (mapcar #'insn-name (isa-insn-list isa))))
                    (remove-if (lambda (e) (member (first e) have)) (hppa-encodings))))
         (execute (hppa-sym m 'execute))
         (decode (hppa-sym m 'decode))
         (illegal (hppa-sym m 'illegal))
         (step (hppa-sym m 'step))
         (run (hppa-sym m 'run))
         (start (hppa-sym m 'start)))
    `(progn
       ,@(mapcar (lambda (e)
                   `(definsn ,isa ,(first e) ,(second e) (:doc "not described yet: refused")
                      (block hppa-sem (refuse +refused-undescribed+) 0)))
                 missing)
       (defun ,illegal (cpu insn)
         (declare (type hppa cpu) (type (unsigned-byte 32) insn) (ignorable insn))
         (with-isa (,isa)
           (block hppa-sem
             (setf (aref (hppa-cr cpu) +cr-iir+) insn)
             (raise :illegal)
             0)))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defun ,step (cpu)
         (declare (type hppa cpu))
         (with-isa (,isa)
           (when (= (hppa-stop cpu) 0)
             (if (not (zerop (logand (hppa-psw cpu) +psw-n+)))
                 ;; Nullified instruction: clear PSW.N and advance IAQ without executing
                 (let ((next (hppa-iaoq-b cpu)))
                   (declare (type u64 next))
                   (setf (hppa-psw cpu) (logandc2 (hppa-psw cpu) +psw-n+)
                         (hppa-iaoq-f cpu) next
                         (hppa-iasq-f cpu) (hppa-iasq-b cpu)
                         (hppa-iaoq-b cpu) (wrap 64 (+ next 4))))
                 (let* ((pc (logandc2 (hppa-iaoq-f cpu) 3))
                        (word (mem-read 32 (hppa-addr-mask pc) :be)))
                   (declare (type u64 pc) (type u32 word))
                   (setf (hppa-branch-taken cpu) 0)
                   (,execute cpu word)
                   (let ((code (hppa-exc cpu)))
                     (declare (type u16 code))
                     (cond
                       ((= code 0)
                        (let ((bt (hppa-branch-taken cpu)))
                          (declare (type u8 bt))
                          (cond
                            ((= bt 2) nil)
                            ((= bt 1)
                             (setf (hppa-iaoq-f cpu) (hppa-iaoq-b cpu)
                                   (hppa-iasq-f cpu) (hppa-iasq-b cpu)
                                   (hppa-iaoq-b cpu) (hppa-iaoq-n cpu)
                                   (hppa-iasq-b cpu) (hppa-iasq-n cpu)))
                            (t
                             (let ((next (hppa-iaoq-b cpu)))
                               (declare (type u64 next))
                               (setf (hppa-iaoq-f cpu) next
                                     (hppa-iasq-f cpu) (hppa-iasq-b cpu)
                                     (hppa-iaoq-b cpu) (wrap 64 (+ next 4))))))))
                       ((= code +exc-refused+)
                        (setf (hppa-stop cpu) 3))
                       (t nil))))))
           0))
       (defun ,run (cpu n)
         "run up to N steps until an exception is pending or CPU stops; -> steps made"
         (declare (type hppa cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (= (hppa-stop cpu) 0) (= (hppa-exc cpu) 0))
                 do (,step cpu) (setq k (+ k 1)))
           k))
       (defun ,start (cpu pc)
         "start CPU at PC with clean IAQ and no pending exception"
         (declare (type hppa cpu) (type (unsigned-byte 64) pc))
         (with-isa (,isa)
           (setf (hppa-exc cpu) 0
                 (hppa-stop cpu) 0
                 (hppa-refused cpu) 0
                 (hppa-branch-taken cpu) 0
                 (hppa-iaoq-f cpu) pc
                 (hppa-iaoq-b cpu) (wrap 64 (+ pc 4))
                 (hppa-iaoq-n cpu) (wrap 64 (+ pc 8))
                 (hppa-iasq-f cpu) 0
                 (hppa-iasq-b cpu) 0
                 (hppa-iasq-n cpu) 0
                 (hppa-psw cpu) (feature-case (:pa20 +psw-w+) (t 0))))
         0))))

(defmacro define-hppa-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-hppa-cpu ,m)) (hppa-models))))

(define-hppa-cpus)
