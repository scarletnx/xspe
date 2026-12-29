;;;; picshow.lisp - a machine's shown picture (its show.lisp) by the card's programs against the processor's, on random states.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after a machine, a presenter with the calls of src/present/pixelpicture.lisp and the machine's show.lisp: the
;;;; test of the picture that its last DEFINE-PICTURE-SHOW with rows describes. For each state the hash of the card's pixels
;;;; against that of the processor's; the presenter says why it made none.
;;;;
;;;; The processor's picture here is that of the lines' record (ROWS-pixel, src/lib/picrows.lisp), of which the card makes its own.
;;;; Where the machine shows such a state in another way (the pixels of its DEFINE-PICTURE-SHOW are others), that is counted.
;;;;
;;;; A state is the machine's own random one where it has them (tests/grv/picstates.lisp and the machine's picture.lisp). Else
;;;; the first is what the machine's own demonstration leaves, the entry MAIN of its low.lisp when that is loaded before this: its
;;;; last picture. The next ones are made of that:
;;;;
;;;; - a picture of layers (DEFINE-LAYER-ROWS): the memories that it reads are filled at random where the machine keeps them, from
;;;;   the seventh state on its registers too, and its lines are recorded anew. What a line records of them is within the ranges
;;;;   that the picture's text was worked out for, so the record itself is never made up. A memory that the machine reads through a
;;;;   function of its own stays as it is, and is counted.
;;;; - another (DEFINE-PICTURE-ROWS alone): the lines are recorded and the record is filled at random: each line's registers, within
;;;;   the widths that the machine's description gives, the pages that its lines saw, and the memories without pages that are arrays.
;;;;   Both sides make the picture from that record. The program is the demonstration's, the others are not reached.

(in-package :lib)

(defconstant +picshow-states+ 12)
(declaim (type u32 *picshow-seed*))
(defvar *picshow-seed* #x2F6E2B1)

(defun picshow-random (most)
  "a number up to MOST, all ones in its low bits; one in four is a small one"
  (declare (type u32 most))
  (setq *picshow-seed* (wrap 32 (+ (* *picshow-seed* 1664525) 1013904223)))
  (let* ((s *picshow-seed*) (v (logxor (ash s -15) (wrap 32 (* s 65537)))))
    (declare (type u32 s v))
    (logand (if (= (logand (ash s -8) 3) 0) (logand v 15) v) most)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun picshow-element-most (form)
    "the greatest number that the place FORM, (AREF ARRAY I), holds, or nil: it is no such place"
    (when (and (consp form) (eq (first form) 'aref) (symbolp (second form)) (boundp (second form)) (arrayp (symbol-value (second form)))
               (= (length form) 3))
      (let ((type (array-element-type (symbol-value (second form)))))
        (cond ((and (consp type) (eq (first type) 'unsigned-byte)) (- (ash 1 (second type)) 1))
              (t nil)))))

  (defun picshow-write (form mask)
    "the form that writes a random number up to MASK at the place that FORM reads, or nil: FORM is none"
    (case (and (consp form) (first form))
      (aref (let ((most (picshow-element-most form))) (when most `(setf ,form (picshow-random ,(min most mask))))))
      (mem-read (let ((most (min mask (- (ash 1 (second form)) 1)))) `(mem-write ,(second form) ,(third form) (picshow-random ,most) ,@(cdddr form))))
      ;; a memory of which there may be less: 0 past its end
      (if (let ((then (picshow-write (third form) mask))) (when (and then (eql (fourth form) 0)) `(when ,(second form) ,then))))
      (t nil)))

  (defun picshow-given (rows)
    "the forms that fill what the DEFINE-LAYER-ROWS of ROWS reads, in state K, and how much of it they leave as it is"
    (let ((left 0))
      (values
       (loop for (nil kind words bits (var form . keys)) in (cddr (assoc rows *layer-rows*))
             for write = (picshow-write form (- (ash 1 bits) 1))
             if (and write (not (getf keys :still)))
               collect `(when (or ,(eq kind :memory) (> k 6)) (dotimes (,var ,words) ,write))
               and when (getf keys :marks) collect `(dotimes (p ,(floor words (getf keys :page))) (setf (aref ,(getf keys :marks) p) 1)) end
             else do (incf left))
       left)))

  (defun picshow-fill (rows)
    "the forms that fill the record ROWS at random, and how many of its memories they leave as they are"
    (let* ((r (cdr (or (assoc rows *picture-rows*) (error "picshow: no picture rows ~S" rows)))) (key (isa-state (find-isa (getf r :isa)))) (stride (getf r :stride))
           (memories (getf r :memories)) (np (count-if (lambda (m) (getf m :page)) memories)) (left 0))
      (values
       (append
        `((dotimes (y ,(getf r :next))
            (let ((at (* y ,stride)))
              (declare (type u32 at))
              ,@(loop for v in (getf r :values) for i from np
                      collect `(setf (aref ,(getf r :rows) (+ at ,i))
                                     (picshow-random ,(- (ash 1 (core::rf-width (core::regs-file key (if (consp v) (first v) v)))) 1)))))))
        (loop for m in memories
              for width = (getf m :width) for per = (getf m :per) for lane = (floor 32 per) for place = (picshow-element-most (getf m :form))
              for most = (- (ash 1 (min width lane)) 1)
              if (getf m :page)
                collect `(dotimes (i (* ,(getf m :used) ,(/ (getf m :page) per)))
                           (setf (aref ,(getf m :pool) i)
                                 (logand (picshow-random #xFFFFFFFF) ,(loop for e below per sum (ash most (* e lane))))))
              else if (and place (not (getf m :still)))
                     collect `(dotimes (,(getf m :var) ,(getf m :count))
                                (setf ,(getf m :form) (picshow-random ,(min place most))))
              else do (incf left)))
       left))))

(defmacro test-picture-show ()
  (destructuring-bind (name size (x y) pixel rows) (or (first *picture-shows*) (error "picshow: no DEFINE-PICTURE-SHOW with rows is loaded"))
    (let ((own (macro-function 'define-picture-states)) (r (cdr (assoc rows *picture-rows*))) (demo (car (rassoc "main" core::*ctil-entries* :test #'equal)))
          (made-here (intern (format nil "~A-PIXEL" (symbol-name rows)) (symbol-package rows)))
          (card (intern (format nil "~A-CARD" (symbol-name name)) (symbol-package name)))
          (layers (assoc rows *layer-rows*)) (line (intern (format nil "~A-LINE" (symbol-name rows)) (symbol-package rows))))
      (multiple-value-bind (fill left) (cond (own (values nil 0)) (layers (picshow-given rows)) (t (picshow-fill rows)))
        `(progn
           ;; the program's entry is this file's
           (eval-when (:compile-toplevel :load-toplevel :execute)
             (setq core::*ctil-entries* (remove "main" core::*ctil-entries* :key #'cdr :test #'equal)))
           (define-picture-hash shown-hash ,size (,x ,y) (ash ,pixel -8))
           (define-picture-hash rows-hash ,size (,x ,y) (,made-here ,x ,y))
           (defun shown-plain ()
             "1: every pixel of the processor's picture is the first one's colour"
             (let* ((size ,size) (first (let ((,x 0) (,y 0)) (declare (type u32 ,x ,y)) (ash ,pixel -8))))
               (declare (type u32 size first))
               (dotimes (,y (ash size -16) 1)
                 (dotimes (,x (logand size #xFFFF))
                   (when (/= (ash ,pixel -8) first) (return-from shown-plain 0))))))
           (define-entry main "main" ()
             (let ((differ 0) (unmade 0) (plain 0) (other 0))
               (declare (type u32 differ unmade plain other))
               ,@(when (and demo (not own)) `((,demo)))
               (if (/= (present:present-open ,(first (getf r :size)) ,(second (getf r :size)) 2) 0)
                   (progn (host-write-string "SKIP: no device") (host-newline))
                   (progn
                     (dotimes (k +picshow-states+)
                       ,@(if own
                             '((picture-make k))
                             `((when (or (> k 0) ,(null demo))
                                 ,@(when layers fill)
                                 ,(let ((line (if layers (second layers) line)))
                                    `(progn (,line 0) (loop for y of-type u32 from 1 below ,(second (getf r :now)) do (,line y))))
                                 ,@(unless layers fill))))
                       (setq *picture-hash-made* 0 *picture-hash-due* 1)
                       (let ((made (,card)))
                         (declare (type u32 made))
                         (setq plain (+ plain (shown-plain)))
                         (if (or (= made 0) (= *picture-hash-made* 0))
                             (setq unmade (+ unmade 1))
                             (let ((want (rows-hash)))
                               (declare (type u64 want))
                               (when (/= want (shown-hash)) (setq other (+ other 1)))
                               (unless (= want *picture-hash-made*)
                                 (host-write-string "state ") (host-write-udec k) (host-write-string " differs") (host-newline)
                                 (setq differ (+ differ 1)))))))
                     (host-write-string ,(format nil "~(~A~): " name)) (host-write-udec +picshow-states+)
                     (host-write-string ,(if own " states of its own, " (format nil " ~:[random records~;pictures of its demonstration's, the first as it was~], ~D memories as they were, " demo left)))
                     (host-write-udec differ) (host-write-string " differ, ") (host-write-udec unmade) (host-write-string " not made, ")
                     (host-write-udec plain) (host-write-string " of one colour, ") (host-write-udec other) (host-write-string " that the machine shows another way") (host-newline)
                     (present:present-close))))))))))
#+ctil (test-picture-show)
