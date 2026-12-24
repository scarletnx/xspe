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
;;;; the memories have as the line begins. The events of :MOST and :MEET are told once a line, a :TELL for each sprite; for a :MEET the search goes over the sprites' dots. A line's program is the backdrop, the layers that are on, the sprites and the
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
            (*values* (sym "*~A-values*" name)) (*words* (sym "*~A-program*" name)) (*order* (sym "*~A-order*" name)) (*solid* (sym "*~A-solid*" name)) (wide (first (getf of :size)))
            (ordered (loop for (nil nil nil . p) in sprites when (getf p :key) maximize (getf p :most))) (meets (some (lambda (s) (getf (cdddr s) :meet)) sprites))
            (draws-of (loop for nil in sprites for k from 0 collect (sym "*~A-draws-~D*" name k))))
        (labels ((put-value (reg form) `(setf (aref ,*values* ,(position reg values-of)) ,form))
               (read-as (x) (layer-rows-reads x reads))
               (add (word) `(setf (aref ,*words* at) ,word at (+ at 1)))
               (event (what p)
                 (when what
                   (destructuring-bind (var form) (cdr (say what))
                     `(let ((,var ,(getf p :n))) (declare (type u32 ,var) (ignorable ,var)) ,form))))
               (said-of (p)
                 ;; the forms that are worked out for a sprite on the line
                 (list (getf p :own) (getf p :key) (getf p :carried) (getf p :told) (when (getf p :meet) (list (getf p :dots) (getf p :solid) (getf p :wide) (getf p :left)))))
               (sorted (p words)
                 ;; TO, the place of the sprite among those that the line has
                 (if (getf p :key)
                     `(let ((key ,(read-as (getf p :key))))
                        (declare (type u32 key))
                        (setq to have)
                        (loop while (and (> to 0) (,(if (getf p :last) '< '>) (aref ,*order* (- to 1)) key)) do
                          (setf (aref ,*order* to) (aref ,*order* (- to 1)))
                          (dotimes (w ,words) (setf (aref ,*list* (+ first-one (* to ,words) w)) (aref ,*list* (+ first-one (* (- to 1) ,words) w))))
                          (setq to (- to 1)))
                        (setf (aref ,*order* to) key))
                     `(setq to have)))
               (meeting (p)
                 ;; the dots of the sprite on the screen; the first one that another sprite of the line has too is told, once a line
                 `(progn
                    (when (= have 0) (dotimes (i ,wide) (setf (aref ,*solid* i) 0)))
                    (dotimes (,(getf p :across) ,(read-as (getf p :wide)))
                      (let ((at-x ,(let ((v `(+ (the s32 ,(read-as (getf p :left))) (the s32 ,(getf p :across))))) (if (getf p :around) `(logand ,v ,(1- (getf p :around))) v))))
                        (declare (type s32 at-x))
                        (when (and (= met 0) (>= at-x 0) (< at-x ,wide))
                          (let ((,(getf of :x) (the u32 at-x)))
                            (declare (type u32 ,(getf of :x)) (ignorable ,(getf of :x)))
                            ,(layer-rows-let
                              (getf p :dots) (list (getf p :solid)) reads
                              `(when ,(read-as (getf p :solid))
                                 (when (/= (aref ,*solid* ,(getf of :x)) 0) (setq met 1) ,(event (getf p :meet) p))
                                 (setf (aref ,*solid* ,(getf of :x)) 1)))))))))
               (walk (p body)
                 ;; BODY for each number N of the table, in its order; what BODY gives is the next one of a list
                 (let ((n (getf p :n)))
                   (if (getf p :next)
                       `(let ((link 0))
                          (declare (type u32 link))
                          (dotimes (seen ,(getf p :count))
                            (when (or (>= link ,(getf p :count)) (and (> seen 0) (= link 0))) (return))
                            (let ((,n link)) (declare (type u32 ,n)) ,body)))
                       `(dotimes (,n ,(getf p :count)) ,body)))))
          (let ((body
                  `(progn
                     ,@(loop for (reg form) in line collect (put-value reg (read-as form)))
                     ,(add (word 1))
                     ,@(loop for (kind nil stage . p) in parts
                             collect
                             (if (eq kind :layer)
                                 `(when ,(read-as (getf p :when)) ,(add (word stage)))
                                 (let ((n (getf p :n)) (row (getf p :row)) (words (getf p :words)) (after (getf p :after)))
                                   `(let ((have 0) (first-one ,*used*) (to 0) (met 0) ,@(loop for (c) in (getf p :carried) collect (list c 0)))
                                      (declare (type u32 have first-one to met ,@(mapcar #'first (getf p :carried))) (ignorable first-one met))
                                      ,(put-value (getf p :first) *used*)
                                      (when ,(read-as (getf p :when))
                                        ,(walk p
                                          (layer-rows-let
                                            (getf p :before) (list (getf p :end) (getf p :skip) (getf p :next) (getf p :raw) (getf p :tall) (said-of p) after) reads
                                            `(progn
                                               ,@(when (getf p :end) `((when ,(read-as (getf p :end)) (return))))
                                               (let ((row ,(read-as (getf p :raw))))
                                                 (declare (type s32 row))
                                                 (when (and (<= 0 row) (< row ,(read-as (getf p :tall))) ,@(when (getf p :skip) `((not ,(read-as (getf p :skip))))))
                                                   ,@(when (< (getf p :most) (getf p :count)) `((when (= have ,(getf p :most)) ,(event (getf p :event) p) (return))))
                                                   (let ((,row (the u32 row)))
                                                     (declare (type u32 ,row) (ignorable ,row))
                                                     ,(layer-rows-let
                                                       after (said-of p) reads
                                                       `(progn
                                                          ,(sorted p words)
                                                          ,@(loop for w below words
                                                                  collect `(setf (aref ,*list* (+ first-one (* to ,words) ,w))
                                                                                 (logior 0 ,@(loop for (place form) in (getf p :own)
                                                                                                   when (= (floor place 32) w)
                                                                                                     collect `(wrap 32 (ash ,(read-as form) ,(mod place 32)))))))
                                                          ,@(when (getf p :meet) (list (meeting p)))
                                                          ,@(loop for (what test) in (getf p :told) collect `(when ,(read-as test) ,(event what p)))
                                                          ,@(when (getf p :carried) `((psetq ,@(loop for (c form) in (getf p :carried) append (list c (read-as form)))))))))
                                                   (setq have (+ have 1) ,*used* (+ ,*used* ,words))))
                                               ,@(when (getf p :next) `((setq link ,(read-as (getf p :next)))))))))
                                      ,(put-value (getf p :how-many) 'have)
                                      ,(let ((draws (nth (position p sprites :key #'cdddr) draws-of)))
                                         `(progn
                                            (loop while (< ,draws have) do (setq ,draws (max 1 (* 2 ,draws))))
                                            (when (> ,draws 0)
                                              (dotimes (k (min ,draws ,(getf p :most))) ,(add `(+ ,(word stage) k)))
                                              ,(add (word (1+ stage))))))))))
                     ,@(when (getf of :mix) (list (add (word (getf of :mix)))))
                     ,(add (word (getf of :stage)))
                     (loop while (< at ,steps) do ,(add 0)))))
            (let* ((colours (say (its "COLOURS"))) (unknown (set-difference given said)))
              (when unknown (error "define-layer-rows ~A: ~A has no ~{~A~^, ~}" name picture (mapcar #'first unknown)))
              `(progn
                 (declaim (type (simple-array u32 (,(length values-of))) ,*values*) (type (simple-array u32 (,steps)) ,*words*)
                          ,@(when sprites `((type (simple-array u32 (,room)) ,*list*) (type u32 ,*used* ,@draws-of)))
                          ,@(when ordered `((type (simple-array u32 (,ordered)) ,*order*)))
                          ,@(when meets `((type (simple-array u8 (,wide)) ,*solid*))))
                 (defvar ,*values* (make-array ,(length values-of) :element-type 'u32 :initial-element 0) "the registers of the line that began last")
                 (defvar ,*words* (make-array ,steps :element-type 'u32 :initial-element 0) "its program")
                 ,@(when sprites `((defvar ,*list* (make-array ,room :element-type 'u32 :initial-element 0) "the sprites of the picture's lines")
                                   (defparameter ,*used* 0 "how many words of it the lines so far have")
                                   ,@(loop for d in draws-of collect `(defparameter ,d 0 "how many of them the program of the last line draws"))))
                 ,@(when ordered `((defvar ,*order* (make-array ,ordered :element-type 'u32 :initial-element 0) "the line's sprites' :ORDER")))
                 ,@(when meets `((defvar ,*solid* (make-array ,wide :element-type 'u8 :initial-element 0) "1: a sprite of the line has the dot")))
                 (define-run-variables ,*values* ,*words* ,@(when sprites (list* *list* *used* draws-of)) ,@(when ordered (list *order*)) ,@(when meets (list *solid*)))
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
