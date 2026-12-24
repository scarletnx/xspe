;;;; layerrows.lisp - a machine's side of a picture of layers and sprites: where its memories are, and all the rest derived.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CORE:DEFLAYERS (src/core/layers.lisp) says a picture. A machine that shows it says here how its words are read:
;;;;
;;;;   (define-layer-rows vdp isa.segavdp:mode4
;;;;     (vram i (aref *vdp-vram* i) :page 256 :marks *vdp-vram-marks*)   ; a :MEMORY; the keys are DEFINE-PICTURE-ROWS'
;;;;     (r i (aref *vdp-regs* i))                                        ; a :CHIP
;;;;     (colours i (vdp-cram-rgb i) :page 32 :marks *vdp-cram-marks*)    ; colour number I as #xRRGGBB
;;;;     (overflow n (setq *vdp-status* (logior *vdp-status* #x40))))     ; an event of the search, N the sprite's number
;;;;
;;;;   (vdp-line y)      line Y begins: its values, its sprites, its program. The lines of a picture come in their order
;;;;   (vdp-pixel x y)   the processor's picture, #xRRGGBB
;;;;   (vdp-finish)      the processor's picture, all lines so far
;;;;
;;;; VDP-ROWS is the DEFINE-PICTURE-ROWS of it, for PRESENT:DEFINE-PICTURE-SHOW (:rows vdp-rows).
;;;;
;;;; The search goes through the table in its order until the :END or one sprite more than :MOST. It reads what the :CHIP and
;;;; the memories have as the line begins. A line's program is the backdrop, the layers that are on, the sprites and the
;;;; colour. A program is a draw of a graphics chip: so that a picture is few of them, it has a power of two of sprites, never
;;;; fewer than the line above. One past the line's last is nothing.

(in-package :lib)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-layer-rows))

  (defun layer-rows-reads (x reads)
    "X with the reads of the picture's memories as the machine's forms: READS ((name variable form) ...)"
    (cond ((atom x) x)
          ((and (symbolp (car x)) (assoc (car x) reads))
           (destructuring-bind (var form) (cdr (assoc (car x) reads))
             `(let ((,var ,(layer-rows-reads (second x) reads))) (declare (type u32 ,var)) ,form)))
          (t (cons (layer-rows-reads (car x) reads) (layer-rows-reads (cdr x) reads)))))

  (defun layer-rows-let (lets forms reads body)
    "BODY with those of LETS that FORMS need"
    (let ((needed (mapcar #'first (core::layers-needed (mapcar (lambda (l) (list (first l) (second l))) lets) forms))))
      (reduce (lambda (l inner)
                (if (member (first l) needed)
                    `(let ((,(first l) ,(layer-rows-reads (second l) reads))) ,@(unless (eq (third l) t) `((declare (type ,(third l) ,(first l))))) ,inner)
                    inner))
              lets :from-end t :initial-value body))))

(defmacro define-layer-rows (name picture &rest given)
  (let* ((of (core:layers-of picture)) (files (getf of :files)) (line (getf of :line)) (parts (getf of :parts)) (y (getf of :y)) (steps (getf of :steps)) (room (getf of :room))
         (sprites (remove :layer parts :key #'first)) (package (symbol-package y))
         (values-of (append (mapcar #'first line) (loop for (nil nil nil . p) in sprites append (list (getf p :first) (getf p :how-many)))))
         (said nil) (reads nil))
    (labels ((sym (fmt &rest args) (intern (string-upcase (apply #'format nil fmt args)) *package*))
             (its (what) (intern (string-upcase (format nil "~A" what)) package))
             (word (stage) (ash stage 8))
             (say (what)
               (let ((g (find what given :key #'first :test #'core::same-name-p)))
                 (unless g (error "define-layer-rows ~A: (~A i FORM) is missing, how the machine gives it to ~A" name what picture))
                 (pushnew g said)
                 g)))
      (dolist (f files)
        (destructuring-bind (var form &rest keys) (cdr (say (first f)))
          (when (and keys (eq (second f) :chip)) (error "define-layer-rows ~A: ~A is a :CHIP, read as a line begins: no ~S" name (first f) keys))
          (push (list (first f) var form) reads)))
      (let ((begin (sym "~A-begin" name)) (rows (sym "~A-rows" name)) (*list* (sym "*~A-list*" name)) (*used* (sym "*~A-used*" name))
            (*values* (sym "*~A-values*" name)) (*words* (sym "*~A-program*" name)) (draws-of (loop for nil in sprites for k from 0 collect (sym "*~A-draws-~D*" name k))))
        (flet ((put-value (reg form) `(setf (aref ,*values* ,(position reg values-of)) ,form))
               (read-as (x) (layer-rows-reads x reads))
               (add (word) `(setf (aref ,*words* at) ,word at (+ at 1)))
               (event (p)
                 (when (getf p :event)
                   (destructuring-bind (var form) (cdr (say (getf p :event)))
                     `(let ((,var ,(getf p :n))) (declare (type u32 ,var) (ignorable ,var)) ,form)))))
          (let ((body
                  `(progn
                     ,@(loop for (reg form) in line collect (put-value reg (read-as form)))
                     ,(add (word 1))
                     ,@(loop for (kind nil stage . p) in parts
                             collect
                             (if (eq kind :layer)
                                 `(when ,(read-as (getf p :when)) ,(add (word stage)))
                                 (let ((n (getf p :n)) (row (getf p :row)) (words (getf p :words)) (after (getf p :after)))
                                   `(let ((have 0))
                                      (declare (type u32 have))
                                      ,(put-value (getf p :first) *used*)
                                      (when ,(read-as (getf p :when))
                                        (dotimes (,n ,(getf p :count))
                                          ,(layer-rows-let
                                            (getf p :before) (list (getf p :end) (getf p :skip) (getf p :raw) (getf p :tall) (getf p :own) after) reads
                                            `(progn
                                               ,@(when (getf p :end) `((when ,(read-as (getf p :end)) (return))))
                                               (let ((row ,(read-as (getf p :raw))))
                                                 (declare (type s32 row))
                                                 (when (and (<= 0 row) (< row ,(read-as (getf p :tall))) ,@(when (getf p :skip) `((not ,(read-as (getf p :skip))))))
                                                   ,@(when (< (getf p :most) (getf p :count)) `((when (= have ,(getf p :most)) ,(event p) (return))))
                                                   (let ((,row (the u32 row)))
                                                     (declare (type u32 ,row) (ignorable ,row))
                                                     ,(layer-rows-let
                                                       after (list (getf p :own)) reads
                                                       `(progn
                                                          ,@(loop for w below words
                                                                  collect `(setf (aref ,*list* (+ ,*used* ,w))
                                                                                 (logior 0 ,@(loop for (place form) in (getf p :own)
                                                                                                   when (= (floor place 32) w)
                                                                                                     collect `(wrap 32 (ash ,(read-as form) ,(mod place 32))))))))))
                                                   (setq have (+ have 1) ,*used* (+ ,*used* ,words))))))))
                                      ,(put-value (getf p :how-many) 'have)
                                      ,(let ((draws (nth (position p sprites :key #'cdddr) draws-of)))
                                         `(progn
                                            (loop while (< ,draws have) do (setq ,draws (max 1 (* 2 ,draws))))
                                            (when (> ,draws 0)
                                              (dotimes (k (min ,draws ,(getf p :most))) ,(add `(+ ,(word stage) k)))
                                              ,(add (word (1+ stage))))))))))
                     ,(add (word (getf of :stage)))
                     (loop while (< at ,steps) do ,(add 0)))))
            (let* ((colours (say (its "COLOURS"))) (unknown (set-difference given said)))
              (when unknown (error "define-layer-rows ~A: ~A has no ~{~A~^, ~}" name picture (mapcar #'first unknown)))
              `(progn
                 (declaim (type (simple-array u32 (,(length values-of))) ,*values*) (type (simple-array u32 (,steps)) ,*words*)
                          ,@(when sprites `((type (simple-array u32 (,room)) ,*list*) (type u32 ,*used* ,@draws-of))))
                 (defvar ,*values* (make-array ,(length values-of) :element-type 'u32 :initial-element 0) "the registers of the line that began last")
                 (defvar ,*words* (make-array ,steps :element-type 'u32 :initial-element 0) "its program")
                 ,@(when sprites `((defvar ,*list* (make-array ,room :element-type 'u32 :initial-element 0) "the sprites of the picture's lines")
                                   (defparameter ,*used* 0 "how many words of it the lines so far have")
                                   ,@(loop for d in draws-of collect `(defparameter ,d 0 "how many of them the program of the last line draws"))))
                 (define-run-variables ,*values* ,*words* ,@(when sprites (list* *list* *used* draws-of)))
                 (defun ,begin (,y)
                   ,(format nil "what line Y of ~(~A~)'s picture is made of" name)
                   (declare (type u32 ,y))
                   ,@(when sprites `((when (= ,y 0) (setq ,*used* 0 ,@(loop for d in draws-of append (list d 0))))))
                   (let ((at 0))
                     (declare (type u32 at))
                     ,(layer-rows-let (getf of :lets) (list line parts) reads body))
                   nil)
                 (define-picture-rows ,rows
                   :isa ,picture :step ,(its (format nil "~A-step" picture)) :state (,(its (format nil "make-~A" picture)))
                   :size ,(getf of :size) :x ,(getf of :x) :y ,y :colour ,(its "RGB") :idle 0
                   :program (,steps k (aref ,*words* k))
                   :values ,(loop for r in values-of for i from 0 collect `(,r (aref ,*values* ,i)))
                   :memories (,@(loop for (m kind words) in files
                                      unless (eq kind :chip) collect (destructuring-bind (var form &rest keys) (cdr (say m)) `(,m ,words ,var ,form ,@keys)))
                              ,@(when sprites `((,(its "LIST") ,room i (aref ,*list* i) :words ,*used*)))
                              (,(its "COLOURS") ,(getf of :colours) ,@(cdr colours))))
                 (defun ,(sym "~A-line" name) (y)
                   ,(format nil "line Y of ~(~A~)'s picture begins" name)
                   (declare (type u32 y))
                   (when (< y ,(second (getf of :size)))
                     (,begin y)
                     (,(sym "~A-line" rows) y))
                   nil)
                 (defun ,(sym "~A-finish" name) () (,(sym "~A-finish" rows)))
                 (defun ,(sym "~A-pixel" name) (x y)
                   (declare (type u32 x y))
                   (,(sym "~A-pixel" rows) x y))))))))))
