;;;; exec.lisp - Adapteva Epiphany executor, decoder, fetch, step, run and start.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.epiphany)

(defmacro define-epiphany-cpu (m)
  (let* ((isa (ep-model-isa m))
         (have (mapcar #'insn-name (isa-insn-list isa)))
         (missing (remove-if (lambda (e) (member (epe-name e) have)) (ep-encodings)))
         (execute (ep-sym m 'execute))
         (decode (ep-sym m 'decode))
         (illegal (ep-sym m 'illegal))
         (step (ep-sym m 'step))
         (run (ep-sym m 'run))
         (start (ep-sym m 'start)))
    (when missing
      (error "Epiphany model ~S has ~D encodings without semantics: ~S"
             m (length missing) (mapcar #'epe-name (subseq missing 0 (min 10 (length missing))))))
    `(progn
       (defun ,illegal (cpu insn)
         (declare (type epiphany cpu) (type (unsigned-byte 32) insn) (ignorable insn))
         (with-isa (,isa)
           (block ep-sem
             (raise :illegal)
             0)))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defun ,step (cpu)
         (declare (type epiphany cpu))
         (with-isa (,isa)
           (when (= (ep-stop cpu) 0)
             (let* ((pc (ep-pc cpu))
                    ;; 32-bit little-endian fetch: 16-bit short insns live in bits 15..0
                    (word (mem-read 32 pc :le)))
               (declare (type u32 pc word))
               (setf (ep-npc cpu) pc)
               (,execute cpu word)
               (let ((code (ep-exc cpu)))
                 (declare (type u16 code))
                 (cond
                   ((= code 0) (setf (ep-pc cpu) (ep-npc cpu)))
                   ((or (= code +exc-idle+) (= code +exc-bkpt+) (= code +exc-mbkpt+))
                    (setf (ep-stop cpu) 1))
                   (t (setf (ep-stop cpu) 2))))))
           0))
       (defun ,run (cpu n)
         "run up to N steps until an exception is pending or CPU stops; -> steps made"
         (declare (type epiphany cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (= (ep-stop cpu) 0) (= (ep-exc cpu) 0))
                 do (,step cpu) (setq k (+ k 1)))
           k))
       (defun ,start (cpu pc sp)
         (declare (type epiphany cpu) (type (unsigned-byte 32) pc sp))
         (dotimes (i 64) (setf (aref (ep-r cpu) i) 0))
         (dotimes (i 32) (setf (aref (ep-cr cpu) i) 0))
         (dotimes (i 16) (setf (aref (ep-dma cpu) i) 0))
         (dotimes (i 4) (setf (aref (ep-memr cpu) i) 0))
         (dotimes (i 4) (setf (aref (ep-mesh cpu) i) 0))
         (setf (ep-exc cpu) 0
               (ep-trap-num cpu) 0
               (ep-stop cpu) 0
               (ep-pc cpu) pc
               (ep-npc cpu) pc
               (ep-config cpu) 0
               (ep-status cpu) 1
               (aref (ep-r cpu) 13) sp)
         0))))

(defmacro define-epiphany-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-epiphany-cpu ,m)) (ep-models))))

(define-epiphany-cpus)
