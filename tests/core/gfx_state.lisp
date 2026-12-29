;;;; gfx_state.lisp - the copy and the key of a whole graphics state (src/core/gfx/statekey.lisp), over every element of every
;;;; field of *GFX-FIELDS*; and the copy that leaves groups out (DEFINE-GFX-COPY-FN, gfx.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The copy: each element arrives, and the groups that a copy leaves out stay as they were. The key: the lowest and the
;;;; highest bit of each element, changed alone, give keys that are all different and none the first one, so that no two
;;;; elements share a place in a word and none is missing; and the highest bits of two elements of 64 bits, changed together,
;;;; change the key too, which a product that carries a difference upwards only would lose.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun st-count (f) (if (and (gff-index f) (not (gff-count f))) (gff-index f) 1))
  (defun st-per-field (e body)
    "the form that finds element E's field: BODY of the field and the form of the index in it"
    (let ((at 0))
      `(cond ,@(loop for (f . more) on *gfx-fields*
                     collect (let ((from at))
                               (incf at (st-count f))
                               `(,(if more `(< ,e ,at) t) ,(funcall body f (if (= (st-count f) 1) 0 `(- ,e ,from))))))))))

(defmacro st-elements () (reduce #'+ (mapcar #'st-count *gfx-fields*)))
(defmacro st-ends ()
  "the lowest and the highest bits of all elements: one of an element of one bit"
  (loop for f in *gfx-fields* sum (* (st-count f) (min 2 (gfx-type-width (gff-type f))))))

(defmacro define-st-fns ()
  `(progn
     (defun st-bits (g e)
       "the bits of element E of the state G, the fields' elements numbered in turn"
       (declare (type gfx g) (type u32 e))
       ,(st-per-field 'e (lambda (f i) (gfx-field-bits f 'g i))))
     (defun st-width (e)
       (declare (type u32 e))
       ,(st-per-field 'e (lambda (f i) (declare (ignore i)) (gfx-type-width (gff-type f)))))
     (defun st-sampled-p (e)
       "is E of a texture or a sampler?"
       (declare (type u32 e))
       ,(st-per-field 'e (lambda (f i) (declare (ignore i)) (if (member (symbol-name (gff-group f)) '("TEXTURE" "SAMPLER") :test #'string=) 1 0))))
     (defun st-set (g e bits)
       (declare (type gfx g) (type u32 e) (type u64 bits))
       ,(st-per-field 'e (lambda (f i)
                           (let* ((w (gfx-type-width (gff-type f))) (acc (gfx-sym 'gfx (gff-slot f))) (v `(ldb (byte ,w 0) bits))
                                  (type (gfx-lisp-type (gff-type f))))
                             `(setf ,(if (and (gff-index f) (not (gff-count f))) `(aref (,acc g) ,i) `(,acc g))
                                    ,(cond ((eq type 'single-float) `(bits-f32 ,v))
                                           ((char= (char (symbol-name type) 0) #\S) `(sext ,w ,v))
                                           (t v))))))
       nil)
     (defun st-key (gfx)
       "the key over all fields"
       (declare (type gfx gfx))
       ,(gfx-key-form *gfx-fields* (lambda (f i) (gfx-field-bits f 'gfx i))))))
(define-st-fns)
(define-gfx-state-copy st-copy "the whole state")

(declaim (type gfx *st-a* *st-b*) (type (simple-array (unsigned-byte 64) (16384)) *st-keys*))
(defparameter *st-a* (make-gfx))
(defparameter *st-b* (make-gfx))
(defparameter *st-keys* (make-array 16384 :element-type '(unsigned-byte 64) :initial-element 0))

(defun st-value (e salt)
  "a value for element E, another for another SALT. No float's exponent is all ones: a NaN's bits need not outlive a load"
  (declare (type u32 e) (type u64 salt))
  (let ((v (gfx-mix-word (+ e 1) salt)))
    (declare (type u64 v))
    (if (= (st-width e) 32) (logand v #xBFFFFFFF) v)))

(defun st-fill (g salt)
  (declare (type gfx g) (type u64 salt))
  (dotimes (e (st-elements)) (st-set g e (st-value e salt))))

(defun st-wrong (g salt sampled-salt)
  "how many elements of G do not have the value that ST-FILL gives with SALT, those of textures and samplers with SAMPLED-SALT"
  (declare (type gfx g) (type u64 salt sampled-salt))
  (let ((wrong 0))
    (declare (type u32 wrong))
    (dotimes (e (st-elements) wrong)
      (unless (= (st-bits g e) (ldb (byte (st-width e) 0) (st-value e (if (= (st-sampled-p e) 1) sampled-salt salt))))
        (setq wrong (+ wrong 1))))))

(defun st-same-keys (n)
  "how many of the first N keys are another's too"
  (declare (type (integer 0 16384) n))
  (let ((same 0))
    (declare (type u32 same))
    (dotimes (i n same)
      (let ((k (aref *st-keys* i)) (found 0))
        (declare (type u64 k) (type u32 found))
        (dotimes (j i) (when (= (aref *st-keys* j) k) (setq found 1)))
        (setq same (+ same found))))))

(define-entry main "main" ()
  (let ((n 0) (lost 0) (pairs 0))
    (declare (type (integer 0 16383) n) (type u32 lost pairs))
    (st-fill *st-a* 11)
    (st-fill *st-b* 12)
    (gfx-copy-draw-state *st-b* *st-a*)
    (format t "a draw's state copied: ~D elements wrong~%" (st-wrong *st-b* 11 12))
    (st-fill *st-b* 13)
    (st-copy *st-b* *st-a*)
    (format t "the whole state copied: ~D elements wrong, ~D of the source~%" (st-wrong *st-b* 11 11) (st-wrong *st-a* 11 11))
    (let ((first (st-key *st-a*)))
      (declare (type u64 first))
      (format t "the copy's key: ~A~%" (if (= (st-key *st-b*) first) "the source's" "ANOTHER"))
      ;; each element's lowest and highest bit alone
      (setf (aref *st-keys* 0) first n 1)
      (dotimes (e (st-elements))
        (dotimes (high (min 2 (st-width e)))
          (let ((old (st-bits *st-a* e)))
            (declare (type u64 old))
            (st-set *st-a* e (logxor old (ash 1 (if (= high 1) (- (st-width e) 1) 0))))
            (setf (aref *st-keys* n) (st-key *st-a*) n (+ n 1))
            (st-set *st-a* e old))))
      (format t "one bit changed: ~A, ~D keys seen before~%" (if (= n (+ 1 (st-ends))) "every element" "NOT EVERY ELEMENT")
              (st-same-keys n))
      ;; the highest bits of two elements of 64 bits
      (dotimes (e (st-elements))
        (when (= (st-width e) 64)
          (let ((old (st-bits *st-a* e)))
            (declare (type u64 old))
            (st-set *st-a* e (logxor old (ash 1 63)))
            (dotimes (d e)
              (when (and (= (st-width d) 64) (< (- e d) 64))
                (let ((was (st-bits *st-a* d)))
                  (declare (type u64 was))
                  (st-set *st-a* d (logxor was (ash 1 63)))
                  (when (= (st-key *st-a*) first) (setq lost (+ lost 1)))
                  (setq pairs (+ pairs 1))
                  (st-set *st-a* d was))))
            (st-set *st-a* e old))))
      (format t "two highest bits changed: pairs ~A, ~D with the first key~%" (if (> pairs 100) "tried" "MISSING") lost))))
