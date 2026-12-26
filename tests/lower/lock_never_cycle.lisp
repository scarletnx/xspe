;;;; lock_never_cycle.lisp - dense mutual-recursion SCCs under DEFLOCK :NEVER (#5210)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Regression test: both a 40-function mutually recursive ring with no lock ops
;;;; (pruned by reverse-reachability) and a 40-function mutually recursive ring
;;;; that reaches the lock (solved once per Tarjan SCC) must lower in well under 1s.
(in-package :core)

(declaim (type (unsigned-byte 32) *lnc-depth*))
(defparameter *lnc-depth* 0)

(defun lnc-take () (setq *lnc-depth* (+ *lnc-depth* 1)) nil)
(defun lnc-drop () (setq *lnc-depth* (- *lnc-depth* 1)) nil)
(defun lnc-fake-io (x)
  (declare (type (unsigned-byte 32) x))
  (+ x 10))

(deflock lnc :take lnc-take :release lnc-drop :never (:file))
(host-does :file lnc-fake-io)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun lnc-sym (prefix i)
    (intern (format nil "~A-~D" prefix i) :core)))

(defmacro define-lnc-ring (prefix n with-lock)
  `(progn
     ,@(loop for i below n
             for nm = (lnc-sym prefix i)
             for n1 = (lnc-sym prefix (mod (+ i 1) n))
             for n2 = (lnc-sym prefix (mod (+ i 2) n))
             collect `(defun ,nm (d)
                        (declare (type (unsigned-byte 32) d))
                        ,@(when (and with-lock (= i 0))
                            '((lnc-take) (lnc-drop)))
                        (if (= d 0)
                            ,i
                            (+ (,n1 (- d 1)) (,n2 (- d 1))))))))

;; 40-function dense mutual recursion with no lock ops anywhere inside
(define-lnc-ring "LNC-A" 40 nil)
;; 40-function dense mutual recursion where node 0 takes+drops lnc (all 40 reach lnc)
(define-lnc-ring "LNC-B" 40 t)

(define-entry main "main" ()
  (let ((a (lnc-a-0 3))
        (b (lnc-b-0 3))
        (c (lnc-fake-io 5)))
    (declare (type (unsigned-byte 32) a b c))
    (host-write-udec a) (host-write-char 32)
    (host-write-udec b) (host-write-char 32)
    (host-write-udec c) (host-write-char 32)
    (host-write-udec *lnc-depth*)
    (host-newline))
  nil)

#-ctil (main)
