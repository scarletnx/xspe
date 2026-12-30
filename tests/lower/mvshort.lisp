;;;; mvshort.lisp - branches that give different numbers of values, lowered
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; MULTIPLE-VALUE-BIND keeps each value that the taken branch gives and makes the missing ones NIL (CLHS 5.1.2.3 and
;; MULTIPLE-VALUE-BIND), which in the static subset is the zero of the type the other branches give: 0, 0.0, nil. Each form
;; is run with both branches taken, with integers and with floats.
(in-package :core)
(defmacro shorts (name (p) ints floats)
  "NAME-I and NAME-F: functions of the boolean P whose bodies are INTS and FLOATS"
  (let ((i (intern (format nil "~a-I" name))) (f (intern (format nil "~a-F" name))))
    `(progn (defun ,i (,p) (declare (type boolean ,p)) ,ints)
            (defun ,f (,p) (declare (type boolean ,p)) ,floats))))
(shorts s-if (p) (if p (values 1 2 3) 7) (if p (values 1.5 2.5 3.5) 7.5))
(shorts s-else (p) (if p 7 (values 1 2 3)) (if p 7.5 (values 1.5 2.5 3.5)))
(shorts s-two (p) (if p (values 1 2 3) (values 8 9)) (if p (values 1.5 2.5 3.5) (values 8.5 9.5)))
(shorts s-cond (p) (cond (p (values 1 2 3)) (t 7)) (cond (p (values 1.5 2.5 3.5)) (t 7.5)))
(shorts s-case (p) (case (if p 1 2) (1 (values 1 2 3)) (t 7)) (case (if p 1 2) (1 (values 1.5 2.5 3.5)) (t 7.5)))
(shorts s-casenil (p) (case (if p 1 2) (1 (values 1 2 3))) (case (if p 1 2) (1 (values 1.5 2.5 3.5))))
(shorts s-when (p) (when p (values 1 2 3)) (when p (values 1.5 2.5 3.5)))
(shorts s-unless (p) (unless p (values 1 2 3)) (unless p (values 1.5 2.5 3.5)))
(shorts s-let (p) (let ((x 7)) (if p (values 1 2 x) x)) (let ((x 7.5)) (if p (values 1.5 2.5 x) x)))
(shorts s-ret (p)
        (block b (when p (return-from b (values 1 2 3))) 7)
        (block b (when p (return-from b (values 1.5 2.5 3.5))) 7.5))
(shorts s-ret1 (p)
        (block b (when p (return-from b 7)) (values 1 2 3))
        (block b (when p (return-from b 7.5)) (values 1.5 2.5 3.5)))
(shorts s-fn (p) (if p (s-if-i t) 9) (if p (s-if-f t) 9.5))
(defun s-types (p)
  "values of several types past the first"
  (declare (type boolean p))
  (if p (values 1 2.5 t -4) 7))
(defun s-rec (n)
  "a recursive function's values, whose number the fixpoint finds"
  (declare (type (unsigned-byte 8) n))
  (if (= n 0) 5 (if (= n 1) (values 6 7) (s-rec (- n 2)))))
(defvar *yes* 1)
(defmacro shown (x scale)
  "X, a value or NIL, times SCALE: in Lisp a missing value is NIL, here its type's zero"
  `(host-write-dec (if ,x (truncate (* ,x ,scale)) 0)))
(defmacro show (&rest names)
  "the three values of each function NAME-I and NAME-F, for a true and a false argument"
  `(progn
     ,@(loop for n in names
             append (loop for (suffix scale) in '(("I" 1) ("F" 2.0))
                          for fn = (intern (format nil "~a-~a" n suffix))
                          append (loop for test in '((= *yes* 1) (= *yes* 0))
                                       collect `(multiple-value-bind (a b c) (,fn ,test)
                                                  (shown a ,scale) (host-write-string " ")
                                                  (shown b ,scale) (host-write-string " ")
                                                  (shown c ,scale) (host-write-string "; "))))
             collect '(host-newline))))
(define-entry main "main" ()
  (show s-if s-else s-two s-cond s-case s-casenil s-when s-unless s-let s-ret s-ret1 s-fn)
  ;; the form in the MULTIPLE-VALUE-BIND itself, and the first value alone
  (multiple-value-bind (a b c) (if (= *yes* 1) (values 1 2 3) 0) (shown a 1) (shown b 1) (shown c 1))
  (host-write-dec (+ (s-if-i (= *yes* 0)) 1))
  (host-newline)
  (multiple-value-bind (a b c d) (s-types (= *yes* 1)) (shown a 1) (shown b 2.0) (host-write-dec (if c 1 0)) (shown d 1))
  (host-write-string " ")
  (multiple-value-bind (a b c d) (s-types (= *yes* 0)) (shown a 1) (shown b 2.0) (host-write-dec (if c 1 0)) (shown d 1))
  (host-newline)
  ;; an argument that is constant, so that the variant of the function gives one value; the variables' types are declared,
  ;; which NIL does not have in Lisp
  #-ctil (host-write-dec 704)
  #+ctil (progn (multiple-value-bind (a b) (s-else-i t) (declare (type (signed-byte 32) a b)) (host-write-dec (+ (* a 10) b)))
                (multiple-value-bind (a b) (s-if-f t) (declare (type single-float a b)) (host-write-dec (truncate (+ a b)))))
  (host-newline)
  (dotimes (i 4)
    (multiple-value-bind (a b) (s-rec i) (shown a 1) (host-write-string " ") (shown b 1) (host-write-string "; ")))
  (host-newline))
