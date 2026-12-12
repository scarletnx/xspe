;;;; exec.lisp - S/390 and z/Architecture guest role: per-model decoders, executors, step and run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each model M generates M-DECODE16/32/48, M-EXECUTE16/32/48, M-STEP, M-RUN
;;;; and M-START. An encoding present in the model's binutils table without
;;;; semantics yet is registered as a refusal (+refused-undescribed+, stop 3);
;;;; any bit pattern outside the table raises :illegal (+exc-operation+).

(in-package :isa.s390)

(defmacro define-s390-cpu (m)
  (let* ((i16 (s390-model-isa m 2))
         (i32 (s390-model-isa m 4))
         (i48 (s390-model-isa m 6))
         (dec16 (s390-sym m 'decode16)) (dec32 (s390-sym m 'decode32)) (dec48 (s390-sym m 'decode48))
         (exe16 (s390-sym m 'execute16)) (exe32 (s390-sym m 'execute32)) (exe48 (s390-sym m 'execute48))
         (ill16 (s390-sym m 'illegal16)) (ill32 (s390-sym m 'illegal32)) (ill48 (s390-sym m 'illegal48))
         (step (s390-sym m 'step)) (run (s390-sym m 'run)) (start (s390-sym m 'start))
         (def-am (s390-model-prop m :addr-bits))
         (missing
           (loop for (len isa) in (list (list 2 i16) (list 4 i32) (list 6 i48))
                 for have = (mapcar #'insn-name (isa-insn-list isa))
                 append (loop for e in (s390-encodings m len)
                              unless (member (first e) have)
                                collect (list isa (first e) (second e))))))
    `(progn
       ,@(mapcar (lambda (x)
                   `(definsn ,(first x) ,(second x) ,(third x) (:doc "not described yet: refused")
                      (block s390-sem (refuse +refused-undescribed+) 0)))
                 missing)
       (defun ,ill16 (cpu insn)
         (declare (type s390 cpu) (type (unsigned-byte 16) insn) (ignorable insn))
         (with-isa (,i16) (block s390-sem (raise :illegal) 0)))
       (defun ,ill32 (cpu insn)
         (declare (type s390 cpu) (type (unsigned-byte 32) insn) (ignorable insn))
         (with-isa (,i32) (block s390-sem (raise :illegal) 0)))
       (defun ,ill48 (cpu insn)
         (declare (type s390 cpu) (type (unsigned-byte 48) insn) (ignorable insn))
         (with-isa (,i48) (block s390-sem (raise :illegal) 0)))
       (define-decoder ,dec16 ,i16)
       (define-decoder ,dec32 ,i32)
       (define-decoder ,dec48 ,i48)
       (define-executor ,exe16 ,i16 :illegal ,ill16)
       (define-executor ,exe32 ,i32 :illegal ,ill32)
       (define-executor ,exe48 ,i48 :illegal ,ill48)
       (defun ,step (cpu)
         (declare (type s390 cpu))
         (with-isa (,i32)
           (when (and (= (s390-stop cpu) 0) (= (s390-exc cpu) 0))
             (let* ((pc (s390-mask-addr cpu (s390-pc cpu)))
                    (hw0 (mem 16 pc))
                    (top2 (bit-field hw0 14 2)))
               (cond
                 ((= top2 0)
                  (setf (s390-ilc cpu) 1)
                  (step-begin 2)
                  (,exe16 cpu hw0))
                 ((< top2 3)
                  (let ((hw1 (mem 16 (s390-mask-addr cpu (wrap 64 (+ pc 2))))))
                    (setf (s390-ilc cpu) 2)
                    (step-begin 4)
                    (,exe32 cpu (logior (ash hw0 16) hw1))))
                 (t
                  (let ((hw1 (mem 16 (s390-mask-addr cpu (wrap 64 (+ pc 2)))))
                        (hw2 (mem 16 (s390-mask-addr cpu (wrap 64 (+ pc 4))))))
                    (setf (s390-ilc cpu) 3)
                    (step-begin 6)
                    (,exe48 cpu (logior (ash hw0 32) (ash hw1 16) hw2))))))
             (let ((code (s390-exc cpu)))
               (cond ((= code 0) (step-end))
                     ((= code +exc-refused+) (setf (s390-stop cpu) 3))
                     (t nil)))))
         0)
       (defun ,run (cpu n)
         "Run up to N steps until an exception is pending or CPU stops -> steps executed."
         (declare (type s390 cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (= (s390-stop cpu) 0) (= (s390-exc cpu) 0))
                 do (,step cpu) (setq k (+ k 1)))
           k))
       (defun ,start (cpu pc)
         "Reset pending exception/stop state and start CPU at PC in model's default AMODE."
         (declare (type s390 cpu) (type (unsigned-byte 64) pc))
         (setf (s390-exc cpu) 0 (s390-stop cpu) 0 (s390-refused cpu) 0 (s390-svc-code cpu) 0
               (s390-amode cpu) ,def-am
               (s390-pc cpu) (s390-mask-addr cpu pc)
               (s390-npc cpu) (s390-mask-addr cpu pc))
         0))))

(defmacro define-s390-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-s390-cpu ,m)) (s390-models))))
(define-s390-cpus)
