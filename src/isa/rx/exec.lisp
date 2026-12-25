;;;; exec.lisp - the Renesas RX guest role: per-model executor, decoder, fetch, step, run, and start.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(defmacro define-rx-cpu (m)
  (let* ((isa (rx-model-isa m))
         (missing (let ((have (mapcar #'insn-name (isa-insn-list isa))))
                    (remove-if (lambda (e) (member (first e) have)) (rx-encodings))))
         (execute (rx-sym m 'execute))
         (decode (rx-sym m 'decode))
         (illegal (rx-sym m 'illegal))
         (step (rx-sym m 'step))
         (run (rx-sym m 'run))
         (start (rx-sym m 'start)))
    `(progn
       ,@(mapcar (lambda (e)
                   `(definsn ,isa ,(first e) ,(second e) (:doc "not described yet: refused")
                      (block rx-sem (refuse +refused-undescribed+) 0)))
                 missing)
       (defun ,illegal (cpu insn)
         (declare (type rx cpu) (type (unsigned-byte 32) insn) (ignorable insn))
         (with-isa (,isa)
           (block rx-sem
             (raise :illegal)
             0)))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defun ,step (cpu)
         (declare (type rx cpu))
         (with-isa (,isa)
           (when (= (rx-stop cpu) 0)
             (let* ((pc (rx-pc cpu))
                    ;; fetch 4 bytes left-aligned big-endian for the prefix-free decoder
                    (word (bswap 32 (rx-mem-ld-u 2 pc))))
               (declare (type u32 pc word))
               (setf (rx-npc cpu) pc)
               (,execute cpu word)
               (let ((code (rx-exc cpu)))
                 (declare (type u16 code))
                 (cond
                   ((= code 0) (setf (rx-pc cpu) (rx-npc cpu)))
                   ((= code +exc-refused+) (setf (rx-stop cpu) 3))
                   (t nil)))))
           0))
       (defun ,run (cpu n)
         "run up to N steps until an exception is pending or CPU stops; -> steps made"
         (declare (type rx cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (= (rx-stop cpu) 0) (= (rx-exc cpu) 0))
                 do (,step cpu) (setq k (+ k 1)))
           k))
       (defun ,start (cpu pc sp)
         "start CPU at PC with stack pointer SP in R0/ISP and clean state"
         (declare (type rx cpu) (type (unsigned-byte 32) pc sp))
         (setf (rx-exc cpu) 0
               (rx-trap-vec cpu) 0
               (rx-stop cpu) 0
               (rx-refused cpu) 0
               (rx-pc cpu) pc
               (rx-npc cpu) pc
               (rx-psw cpu) 0
               (rx-fpsw cpu) #x00000100
               (rx-isp cpu) sp
               (aref (rx-r cpu) 0) sp)
         0))))

(defmacro define-rx-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-rx-cpu ,m)) (rx-models))))

(define-rx-cpus)
