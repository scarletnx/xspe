;;;; statekey.lisp - the copy and the key of a whole graphics state, the two things that a draw does with all of its fields
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A state is some 6,400 elements in 488 fields, and what a pipeline bakes some 1,900 of them. DEFINE-GFX-STATE-COPY makes
;;;; the function that copies one state into another, GFX-KEY-FORM the form of a 64-bit key over the fields that it is given.
;;;; Both take the machine's words and vectors for it, not one element at a time. DEFINE-GFX-COPY-FN (gfx.lisp) is the
;;;; element's way, for the copies that convert formats or leave groups out.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-gfx-state-copy gfx-mix-word gfx-field-bits gfx-key-form)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun gfx-block-copy (n width)
    "the forms that copy the N elements of WIDTH bits of the array SA into DA, 32 bytes at a time: a block is read whole
   before any of it is written. DST and SRC may be one state for all that the C compiler knows, so that it keeps each
   element's read behind the write before it; inside a block no write comes between two reads, and it takes the block as
   one or two vectors"
    (let ((step (floor 256 (max 8 width))))
      (flet ((elements (count at)
               (let ((vars (loop for k below count collect (gfx-sym 'e k))))
                 `(let ,(loop for v in vars for k from 0 collect `(,v (aref sa ,(funcall at k))))
                    (setf ,@(loop for v in vars for k from 0 append `((aref da ,(funcall at k)) ,v)))))))
        (multiple-value-bind (blocks rest) (floor n step)
          `(,@(when (> blocks 0)
                `((dotimes (b ,blocks) ,(elements step (lambda (k) `(+ (* b ,step) ,k))))))
            ,@(when (> rest 0)
                (list (elements rest (lambda (k) (+ (* blocks step) k)))))))))))

(defmacro define-gfx-state-copy (name doc)
  "Define (NAME dst src): every field of SRC into DST"
  `(defun ,name (dst src)
     ,doc
     (declare (type gfx dst src))
     ,@(loop for f in *gfx-fields*
             collect (let ((acc (gfx-sym 'gfx (gff-slot f))))
                       (if (and (gff-index f) (not (gff-count f)))
                           `(let ((da (,acc dst)) (sa (,acc src)))
                              ,@(gfx-block-copy (gff-index f) (gfx-type-width (gff-type f))))
                           `(setf (,acc dst) (,acc src)))))
     nil))

(declaim (inline gfx-mix-word))
(defun gfx-mix-word (h w)
  "a step of a key over whole words: W into the accumulator H. One-to-one in H for each W and in W for each H, as GFX-MIX, so that
   one changed word always changes the key. GFX-MIX is for values that leave a word's high bits alone: its product carries a
   difference upwards only, so that bit 63 of two words changed together would give the old key. Here the high half is folded
   onto the low one before the product, and the product's high bits after it"
  (declare (type u64 h w))
  (let* ((x (logxor h w)) (y (wrap 64 (* (logxor x (ash x -32)) #x9E3779B97F4A7C15))))
    (declare (type u64 x y))
    (logxor y (ash y -29))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun gfx-field-bits (f obj i)
    "the form of the bits of element I of field F of the state OBJ (F no array: of F), an unsigned integer of the field's width"
    (let* ((acc (gfx-sym 'gfx (gff-slot f))) (array-p (and (gff-index f) (not (gff-count f))))
           (form (if array-p `(aref (,acc ,obj) ,i) `(,acc ,obj))))
      (cond ((eq (gfx-lisp-type (gff-type f)) 'single-float) `(f32-bits ,form))
            ((and (symbolp (gff-type f)) (char= (char (symbol-name (gff-type f)) 0) #\S))
             `(wrap ,(gfx-type-width (gff-type f)) ,form))
            (t form))))

  (defun gfx-key-form (fields value)
    "the form of a 64-bit key over each element of FIELDS. VALUE of a field and an index (0 for a field that is no array) is the
   form of what is hashed there, no wider than the field. The elements lie side by side in 64-bit words, each field's in
   order, and the words go in turn into four lanes, which GFX-MIX-WORD makes one: a lane waits for its own product only"
    (let ((words nil) (word nil) (at 0) (lanes '(h0 h1 h2 h3)))
      (flet ((flush () (when word (push `(logior ,@(reverse word)) words)) (setq word nil at 0)))
        (dolist (f fields)
          (let ((width (max 8 (gfx-type-width (gff-type f)))))
            (dotimes (i (if (and (gff-index f) (not (gff-count f))) (gff-index f) 1))
              (when (> (+ at width) 64) (flush))
              (push `(ash (the (unsigned-byte ,width) ,(funcall value f i)) ,at) word)
              (incf at width))))
        (flush))
      `(let ((h0 +gfx-fnv-offset+) (h1 #x9E3779B97F4A7C15) (h2 #xC2B2AE3D27D4EB4F) (h3 #x165667B19E3779F9))
         (declare (type u64 ,@lanes))
         ,@(loop for w in (nreverse words) for k from 0
                 collect (let ((h (nth (mod k 4) lanes))) `(setq ,h (gfx-mix-word ,h ,w))))
         (gfx-mix-word (gfx-mix-word (gfx-mix-word h0 h1) h2) h3)))))
