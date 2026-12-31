;;;; run.lisp - test harness helpers for TI C6x evaluation tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defvar *pass* 0)
(defvar *fail* 0)

(defun chk (label got want)
  (if (equal got want)
      (incf *pass*)
      (progn
        (incf *fail*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

(defun summary (suite)
  (format t "~A: ~D passed, ~D failed~%" suite *pass* *fail*)
  (unless (= *fail* 0) (error "~A had ~D failures" suite *fail*)))

(defun spaced (model words)
  "WORDS with NOP 9 after each, so that each finds the results of all before it."
  (loop for w in words collect w collect (c6x-encode model 'nop.nfu :op 8)))

(defun run-c6x (model prog &key (pc #x100) (sp #x800) (steps 400) aregs bregs mem)
  (let ((cpu (make-c6x-cpu))
        (start-fn (c6x-sym model 'start))
        (run-fn   (c6x-sym model 'run)))
    (funcall start-fn cpu pc sp)
    (dolist (rv aregs) (setf (aref (c6x-a cpu) (first rv)) (second rv)))
    (dolist (rv bregs) (setf (aref (c6x-b cpu) (first rv)) (second rv)))
    (dolist (mv mem) (c6x-mem-w32 cpu (first mv) (second mv)))
    (c6x-load-program cpu pc prog)
    (funcall run-fn cpu steps)
    cpu))

(defun reg-of (cpu n)
  "Register N of CPU: 0-31 A, 32-63 B, 64-95 the control register N-64."
  (cond ((< n 32) (aref (c6x-a cpu) n))
        ((< n 64) (aref (c6x-b cpu) (- n 32)))
        (t (aref (c6x-cr cpu) (- n 64)))))
(defun set-reg-of (cpu n v)
  (cond ((< n 32) (setf (aref (c6x-a cpu) n) v))
        ((< n 64) (setf (aref (c6x-b cpu) (- n 32)) v))
        (t (setf (aref (c6x-cr cpu) (- n 64)) v))))

(defvar *ex-model* :c674x)
(defvar *ex-base* #x7F00) ; the code of an example, outside the data of every example

(defun clear-memory (cpu)
  "the memory is the machine's: what the last example left goes"
  (loop for a from 0 below 65536 by 4 do (c6x-mem-w32 cpu a 0)))

(defun run-ex (asm words before mem after)
  "One example of the manual: WORDS run from *EX-BASE* with the registers BEFORE and the bytes of
   MEM ((address size value)...); AFTER holds (cycles registers mem) states. The memory after a
   store is given as the words the manual prints."
  (let ((cpu (make-c6x-cpu))
        (step-fn (c6x-sym *ex-model* 'step))
        (now 0))
    (clear-memory cpu)
    (funcall (c6x-sym *ex-model* 'start) cpu *ex-base* #x800)
    (c6x-load-program cpu *ex-base* words)
    (dolist (r before) (set-reg-of cpu (first r) (second r)))
    (flet ((bytes (m) (loop for i below (second m)
                            collect (list (logand #xffff (+ (first m) i)) (ldb (byte 8 (* 8 i)) (third m))))))
      (dolist (m mem) (dolist (b (bytes m)) (c6x-mem-w8 cpu (first b) (second b))))
      (dolist (a after)
        (loop while (< now (first a)) do (funcall step-fn cpu) (incf now))
        ;; The flags of the control registers follow the result by one cycle.
        (dolist (r (second a))
          (when (< (first r) 64)
            (chk (format nil "~A after ~D: r~D" asm now (first r)) (reg-of cpu (first r)) (second r))))
        ;; A store is seen here at the end of its packet: the memory is compared in the last state.
        (dolist (m (when (eq a (car (last after))) (third a)))
          (dolist (b (bytes m))
            (chk (format nil "~A after ~D: mem ~X" asm now (first b)) (c6x-mem-r8 cpu (first b)) (second b))))
        (when (find-if (lambda (r) (>= (first r) 64)) (second a))
          (when (= (length after) 1) (funcall step-fn cpu) (incf now))
          (dolist (r (second a))
            (when (>= (first r) 64)
              (chk (format nil "~A after ~D: cr~D" asm now (- (first r) 64)) (reg-of cpu (first r)) (second r)))))))))

(defmacro ex (asm words before mem &rest after)
  `(run-ex ,asm ',words ',before ',mem ',after))
