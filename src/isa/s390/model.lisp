;;;; model.lisp - S/390 and z/Architecture CPU models: S/360, S/370, S/370-XA, ESA/390 and z/Architecture.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One description in src/isa/s390, instantiated for each model of XSPE_S390_MODELS.
;;;; Each model defines three ISAs sharing the S390 state struct, one per instruction
;;;; length (2, 4 and 6 bytes: M-16, M-32, M-48), because bits 0..1 of the first byte
;;;; determine the length directly (00 -> 2 B, 01/10 -> 4 B, 11 -> 6 B).

(in-package :isa.s390)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *s390-models* nil "models loaded in this build, as keywords, last first")
  (defvar *s390-model-props* (make-hash-table :test 'eq) "model keyword -> plist of properties")

  (defparameter *s390-arch-order* '(:s360 :s370 :s370xa :esa390 :zarch))
  (defparameter *s390-cpu-order*
    '(:g5 :g6 :z900 :z990 :z9-109 :z9-ec :z10 :z196 :zec12 :z13 :arch12 :arch13 :arch14 :arch15))

  (defun s390-arch-rank (a)
    (or (position a *s390-arch-order*) (error "unknown S/390 architecture level ~S" a)))

  (defun s390-cpu-rank (c)
    (or (position c *s390-cpu-order*) (error "unknown S/390 binutils CPU ~S" c)))

  (defun s390-models ()
    "the S/390 models loaded in this build, in load order"
    (reverse *s390-models*))

  (defun s390-model-prop (m key &optional default)
    (getf (gethash m *s390-model-props*) key default))

  (defun s390-model-isa (m len)
    "the DEFISA symbol for model M (keyword) and instruction byte length LEN (2, 4 or 6)"
    (intern (format nil "~A-~D" (symbol-name m) (* len 8)) :isa.s390))

  (defun s390-sym (m suffix)
    (intern (format nil "~A-~A" (symbol-name m) (symbol-name suffix)) :isa.s390))

  (defun s390-model-has-enc-p (m modes cpu)
    "true when model M's binutils mode and max-cpu admit an encoding of MODES and CPU"
    (let ((mmode (s390-model-prop m :mode))
          (mcpu (s390-model-prop m :max-cpu)))
      (and (member mmode modes)
           (<= (s390-cpu-rank cpu) (s390-cpu-rank mcpu))))))

(defmacro define-s390-model (name &key arch addr-bits gpr-bits mode max-cpu features doc)
  (let ((kw (intern (symbol-name name) :keyword))
        (i16 (intern (format nil "~A-16" (symbol-name name)) :isa.s390))
        (i32 (intern (format nil "~A-32" (symbol-name name)) :isa.s390))
        (i48 (intern (format nil "~A-48" (symbol-name name)) :isa.s390)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (unless (member ,kw *s390-models*) (push ,kw *s390-models*))
         (setf (gethash ,kw *s390-model-props*)
               (list :arch ,arch :addr-bits ,addr-bits :gpr-bits ,gpr-bits
                     :mode ,mode :max-cpu ,max-cpu :features ',features :doc ,doc)))
       (defisa ,i16 :width 16 :endian :big :state s390 :doc ,(format nil "~A (2-byte)" doc))
       (defisa ,i32 :width 32 :endian :big :state s390 :doc ,(format nil "~A (4-byte)" doc))
       (defisa ,i48 :width 48 :endian :big :state s390 :doc ,(format nil "~A (6-byte)" doc))
       (defmodel ,name :family s390 :isa (,i16 ,i32 ,i48)
         :doc ,doc :features ,features :arch ,arch :addr-bits ,addr-bits :gpr-bits ,gpr-bits :mode ,mode :max-cpu ,max-cpu)
       ',name)))

(defmacro defs390sem (name (&rest params) &body body)
  "DEFSEMANTICS for the S/390 models' one state, in the first model's ISA"
  `(defsemantics ,(s390-model-isa (first (s390-models)) 4) ,name ,params ,@body))
