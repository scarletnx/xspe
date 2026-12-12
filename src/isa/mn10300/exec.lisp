;;;; exec.lisp - MN10300 / AM33 / AM33-2 executor, decoder, fetch, step, run and start.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(defmacro define-mn10300-cpu (m)
  (let* ((isa (mn-model-isa m))
         (have (mapcar #'insn-name (isa-insn-list isa)))
         (missing (remove-if (lambda (e) (member (mne-name e) have))
                             (mn-encodings-for-model m)))
         (execute (mn-sym m 'execute))
         (decode (mn-sym m 'decode))
         (illegal (mn-sym m 'illegal))
         (step (mn-sym m 'step))
         (run (mn-sym m 'run))
         (start (mn-sym m 'start)))
    (when missing
      (error "MN10300 model ~S has ~D encodings without semantics: ~S"
             m (length missing) (mapcar #'mne-name (subseq missing 0 (min 10 (length missing))))))
    `(progn
       (defun ,illegal (cpu insn)
         (declare (type mn10300 cpu) (type (unsigned-byte 32) insn) (ignorable insn))
         (with-isa (,isa)
           (block mn-sem
             (raise :illegal)
             0)))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defun ,step (cpu)
         (declare (type mn10300 cpu))
         (with-isa (,isa)
           (when (= (mn10300-stop cpu) 0)
             (let* ((pc (mn10300-pc cpu))
                    ;; 4-byte left-aligned big-endian fetch word for the prefix-free decoder
                    (word (mem-read 32 pc :be)))
               (declare (type u32 pc word))
               (setf (mn10300-npc cpu) pc)
               (,execute cpu word)
               (let ((code (mn10300-exc cpu)))
                 (declare (type u16 code))
                 (cond
                   ((= code 0) (setf (mn10300-pc cpu) (mn10300-npc cpu)))
                   ((= code +exc-refused+) (setf (mn10300-stop cpu) 3))
                   ((= code +exc-break+) (setf (mn10300-stop cpu) 1))
                   (t (setf (mn10300-stop cpu) 2))))))
           0))
       (defun ,run (cpu n)
         "run up to N steps until an exception is pending or CPU stops; -> steps made"
         (declare (type mn10300 cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (= (mn10300-stop cpu) 0) (= (mn10300-exc cpu) 0))
                 do (,step cpu) (setq k (+ k 1)))
           k))
       (defun ,start (cpu pc sp)
         "start CPU at PC with stack pointer SP and clean architectural state"
         (declare (type mn10300 cpu) (type (unsigned-byte 32) pc sp))
         (dotimes (i 16) (setf (aref (mn10300-r cpu) i) 0))
         (dotimes (i 32) (setf (aref (mn10300-fs cpu) i) 0))
         (dotimes (i 16) (setf (aref (mn10300-xr cpu) i) 0))
         (setf (mn10300-exc cpu) 0
               (mn10300-trap-vec cpu) 0
               (mn10300-stop cpu) 0
               (mn10300-refused cpu) 0
               (mn10300-pc cpu) pc
               (mn10300-npc cpu) pc
               (mn10300-sp cpu) sp
               (mn10300-usp cpu) sp
               (mn10300-ssp cpu) sp
               (mn10300-msp cpu) sp
               (mn10300-epsw cpu) #x00040000 ; FE=1 (FPU enabled)
               (mn10300-mdr cpu) 0
               (mn10300-mdrq cpu) 0
               (mn10300-mcrh cpu) 0
               (mn10300-mcrl cpu) 0
               (mn10300-mcvf cpu) 0
               (mn10300-lir cpu) 0
               (mn10300-lar cpu) 0
               (mn10300-fpcr cpu) 0)
         0))))

(defmacro define-mn10300-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-mn10300-cpu ,m)) (mn-models))))

(define-mn10300-cpus)
