;;;; base.lisp - what every part of xcc stands on: capacities, the stores' access, 64-bit patterns
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; It loads alone, after core's setting.lisp: ctil reads it too, for the optimizer (optwords.lisp).

(in-package :xcc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *grown* nil "the capacities that CAP-GROW gave in a wide build")
  (defun cap (name default)
    "the capacity NAME: the build's --set xcc-NAME=N, else DEFAULT"
    (let ((s (build-setting (format nil "xcc-~A" name))))
      (if s (parse-integer s) default)))
  (defconstant +image-bytes+ (ash 1 31) "an image's code and data lie below this (docs: small code model)")
  (defun cap-grow (name default &optional (per 16))
    "the capacity NAME of a list that grows with the program: the build's --set, else, where xcc-wide says that the host has
     64-bit addresses, more than an image of +IMAGE-BYTES+ can come from: the room is addresses alone, and memory comes as it
     is used (DEFINE-VALLOC). On a narrower host DEFAULT. Never a list that is cleared whole, or that a hash is sized by. PER:
     an entry for so many of the image's bytes, more where its rows would pass an array's 2^31"
    (if (build-setting "xcc-wide")
        (let ((n (cap name (floor +image-bytes+ per)))) (pushnew n *grown*) n)
        (cap name default)))
  (defun pow2-above (n)
    "the least power of two at least 2N (a hash table's size)"
    (let ((p 1)) (loop while (< p (* 2 n)) do (setq p (* p 2))) p)))

(defmacro defaccess (name var)
  "(NAME slot) the counter SLOT of the store in VAR, (NAME slot i) element I of its array SLOT, as
   ctil's RDS and HPS"
  `(defmacro ,name (slot &optional (index nil index-p))
     (let ((reader (intern (format nil "~A-~A" ',name slot) :xcc)))
       (if index-p `(aref (,reader ,',var) ,index) `(,reader ,',var)))))

;; A store whose lists grow with the program (CAP-GROW) passes 2^32 bytes as one struct, which is more than a C compiler
;; takes (this one's sizes and offsets have 32 bits, MSVC's 31). Its grown arrays are globals of their own then.
(defmacro defstore-grown (name var &rest slots)
  "DEFSTORE, but in a wide build each array with as many entries as a CAP-GROW capacity is the global *NAME-SLOT*, which
   its reader NAME-SLOT gives"
  (flet ((grown-p (s) (and (second s) *grown* (>= (symbol-value (second s)) (reduce #'min *grown*)))))
    `(progn
       (defstore ,name ,var ,@(remove-if #'grown-p slots))
       ,@(mapcan (lambda (s)
                   (destructuring-bind (slot size &optional (type '(unsigned-byte 32))) s
                     (let ((array (intern (format nil "*~A-~A*" name slot) :xcc)) (n (symbol-value size)))
                       `((declaim (type (simple-array ,type (,n)) ,array))
                         (defparameter ,array (make-array ,n :element-type ',type :initial-element 0))
                         (defmacro ,(intern (format nil "~A-~A" name slot) :xcc) (store)
                           (declare (ignore store))
                           ',array)))))
                 (remove-if-not #'grown-p slots)))))

(defun s64 (v)
  "the bits V as a signed 64-bit integer"
  (declare (type (unsigned-byte 64) v))
  (if (>= v #x8000000000000000) (- v #x10000000000000000) v))

(defun u64 (v)
  "the 64-bit pattern of the integer V"
  (declare (type (signed-byte 65) v))
  (ldb (byte 64 0) v))

(defun sext32 (v)
  "the low 32 bits of V, sign-extended to 64"
  (declare (type (unsigned-byte 64) v))
  (let ((lo (logand v #xFFFFFFFF)))
    (declare (type (unsigned-byte 64) lo))
    (if (>= lo #x80000000) (logior lo #xFFFFFFFF00000000) lo)))
