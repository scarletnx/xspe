;;;; run_checks.lisp - what the tests of the kernels on this machine's CPU are made of (steps_run.lisp, aes_run.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :lib)

(declaim (type u32 *run-fails* *run-seed*))
(defparameter *run-fails* 0)
(defparameter *run-seed* 1)

(defun run-random ()
  (setq *run-seed* (wrap 32 (+ (* *run-seed* 1664525) 1013904223)))
  (the u32 (logxor *run-seed* (ash *run-seed* -15))))

(defun run-fill (ea n seed)
  (declare (type u32 ea n seed))
  (dotimes (i n) (mem-write 8 (+ ea i) (logand (+ (* i 73) seed) #xFF))))

(defmacro run-check (name &rest forms)
  "NAME and whether all of FORMS hold"
  `(let ((ok (if (and ,@forms) 1 0)))
     (declare (type u32 ok))
     (when (= ok 0) (setq *run-fails* (+ *run-fails* 1)))
     (host-write-string (if (= ok 1) ,(format nil "~A: ok" name) ,(format nil "~A: WRONG" name)))
     (host-newline)))

(defmacro hex-at (ea hex)
  "the bytes HEX to EA, a whole number of words"
  `(progn ,@(loop for i below (length hex) by 8
                  collect `(mem-write 32 (+ ,ea ,(floor i 2)) ,(parse-integer hex :start i :end (+ i 8) :radix 16) :be))))

(defmacro digest-is (ea hex)
  "whether the bytes HEX, a whole number of words, stand at EA"
  `(let ((ok 1))
     (declare (type u32 ok))
     ,@(loop for i below (length hex) by 8
             collect `(when (/= (mem-read 32 (+ ,ea ,(floor i 2)) :be) ,(parse-integer hex :start i :end (+ i 8) :radix 16)) (setq ok 0)))
     (= ok 1)))

;; the kernel's text, which has a name of its own where the build found instructions for its steps
(defmacro kernel-text (name) (or (find-symbol (format nil "~A/TEXT" name) :lib) name))
(defmacro text-of (name &rest args) `(,(macroexpand-1 `(kernel-text ,name)) ,@args))
