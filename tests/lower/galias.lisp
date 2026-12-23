;;;; galias.lisp - defvar aliasing a struct or array inside another global (#4255)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; A defvar whose value is a struct or array inside another global (or the same
;; top-level struct as another defvar) must stay the same object in lowered C as
;; under ctil --eval: writes through either name are seen through the other.
(in-package :core)

(defstruct ga-inner (n 0 :type (unsigned-byte 32)))
(defstruct ga-outer
  (i (make-ga-inner) :type ga-inner)
  (buf (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4))))
(defstruct (ga-sub (:include ga-outer)) (extra 0 :type (unsigned-byte 32)))

;; 1. Exact #4255 case: struct and array inside another struct
(defvar *ga-o* (make-ga-outer))
(defvar *ga-i* (ga-outer-i *ga-o*))
(defvar *ga-buf* (ga-outer-buf *ga-o*))
(declaim (type ga-outer *ga-o*) (type ga-inner *ga-i*)
         (type (simple-array (unsigned-byte 32) (4)) *ga-buf*))

;; 2. Reverse lowering discovery order: *ga-i2* touched before *ga-o2*
(defvar *ga-o2* (make-ga-outer))
(defvar *ga-i2* (ga-outer-i *ga-o2*))
(declaim (type ga-outer *ga-o2*) (type ga-inner *ga-i2*))

;; 3. Inherited slot (.base.)
(defvar *ga-sub* (make-ga-sub))
(defvar *ga-sub-i* (ga-outer-i *ga-sub*))
(declaim (type ga-sub *ga-sub*) (type ga-inner *ga-sub-i*))

;; 4. Struct element inside a simple-vector global
(defvar *ga-arr* (vector (make-ga-inner :n 10) (make-ga-inner :n 20)))
(defvar *ga-elem1* (svref *ga-arr* 1))
(declaim (type ga-inner *ga-elem1*))

;; 5. Two top-level defvars pointing to the same struct
(defvar *ga-dup-a* (make-ga-inner :n 3))
(defvar *ga-dup-b* *ga-dup-a*)
(declaim (type ga-inner *ga-dup-a* *ga-dup-b*))

(defun ga-line (label a b)
  (declare (type (unsigned-byte 32) a b))
  (host-write-string label) (host-write-string " ")
  (host-write-udec a) (host-write-string " ") (host-write-udec b) (host-newline))

(define-entry main "main" ()
  ;; 1. struct and array inside struct
  (setf (ga-inner-n (ga-outer-i *ga-o*)) 7)
  (ga-line "outer->var" (ga-inner-n (ga-outer-i *ga-o*)) (ga-inner-n *ga-i*))
  (setf (ga-inner-n *ga-i*) 19)
  (ga-line "var->outer" (ga-inner-n (ga-outer-i *ga-o*)) (ga-inner-n *ga-i*))
  (setf (aref (ga-outer-buf *ga-o*) 2) 42)
  (ga-line "arr-outer->var" (aref (ga-outer-buf *ga-o*) 2) (aref *ga-buf* 2))
  (setf (aref *ga-buf* 2) 99)
  (ga-line "arr-var->outer" (aref (ga-outer-buf *ga-o*) 2) (aref *ga-buf* 2))

  ;; 2. reverse discovery order (*ga-i2* referenced first)
  (setf (ga-inner-n *ga-i2*) 11)
  (setf (ga-inner-n (ga-outer-i *ga-o2*)) (+ (ga-inner-n (ga-outer-i *ga-o2*)) 5))
  (ga-line "rev-order" (ga-inner-n (ga-outer-i *ga-o2*)) (ga-inner-n *ga-i2*))

  ;; 3. inherited slot (.base.)
  (setf (ga-inner-n (ga-outer-i *ga-sub*)) 33)
  (ga-line "include-base" (ga-inner-n (ga-outer-i *ga-sub*)) (ga-inner-n *ga-sub-i*))

  ;; 4. struct element in vector
  (setf (ga-inner-n (svref *ga-arr* 1)) 55)
  (ga-line "vec-elem" (ga-inner-n (svref *ga-arr* 1)) (ga-inner-n *ga-elem1*))

  ;; 5. duplicate root defvars
  (setf (ga-inner-n *ga-dup-a*) 77)
  (ga-line "dup-root" (ga-inner-n *ga-dup-a*) (ga-inner-n *ga-dup-b*))
  nil)
