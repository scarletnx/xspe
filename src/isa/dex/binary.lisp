;;;; binary.lisp - join generated DEX fields to the core assembler [DEX039].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dex)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *dex-rows* nil)
  (defvar *dex-names* (make-hash-table :test 'equal))
  (defvar *dex-codes* (make-array 256 :initial-element nil))
  (defun dex-name (name) (intern (concatenate 'string "DEX-" (string-upcase name))))
  (defun dex-length (fmt) (digit-char-p (char (symbol-name fmt) 0))))

(defmacro defpayload (name code)
  `(defconstant ,(dex-name name) ,code))

(defmacro defdex (name code fmt ref key pattern)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((row '(,name ,code ,fmt ,ref ,key ,pattern)))
       (push row *dex-rows*)
       (setf (aref *dex-codes* ,code) row (gethash ,name *dex-names*) row))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dex-assemble (name &rest args)
    "Encode one instruction. Field names follow the Android format diagrams."
    (let* ((row (or (gethash name *dex-names*) (error "unknown DEX instruction ~A" name)))
           (id (dex-name name)) (fields (insn-fields (find-insn 'dex id))))
      (loop for (k v) on args by #'cddr do
        (let* ((field (find (symbol-name k) fields :key (lambda (item) (symbol-name (first item))) :test #'equal))
               (w (third field)))
          (unless (and field (integerp v) (<= (- (ash 1 (1- w))) v) (< v (ash 1 w)))
            (error "DEX field ~A cannot hold ~S" k v))))
      (let ((word (apply #'isa-encode 'dex id args)))
        (loop for i below (dex-length (third row)) collect (ldb (byte 16 (* i 16)) word)))))

  (defun dex-read (units &optional (pos 0))
    "Return the mnemonic, raw field plist, next code unit and instruction word."
    (let* ((row (aref *dex-codes* (wrap 8 (aref units pos))))
           (name (car row)))
      (unless name (error "reserved DEX opcode at ~D" pos))
      (let* ((n (dex-length (third row))) (end (+ pos n))
             (info (find-insn 'dex (dex-name name))))
        (when (> end (length units)) (error "truncated DEX at ~D" pos))
        (let ((word (loop for i below n sum (ash (aref units (+ pos i)) (* 16 i)))))
          (unless (= (logand word (insn-mask info)) (insn-match info))
            (error "DEX payload or bad padding at ~D" pos))
          (values name (loop for (field offset w) in (insn-fields info)
                             append (list (intern (symbol-name field) :keyword) (ldb (byte w offset) word)))
                  end word))))))
