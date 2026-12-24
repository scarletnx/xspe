;;;; pixel.lisp - a pixel of the Williams board from one text (src/isa/wmsvideo/pixel.lisp), against the text before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random video RAM and palette, every line and dot: OLD-PIXEL, a dot as
;;;; src/sys/williams drew it before it had these rules, the instructions run by SCREEN-STEP, and their graph
;;;; (DEFINE-PIXEL-NODES). Each instruction left out in turn is missed.

(in-package :isel)

(import '(isa.wmsvideo:screen-memory isa.wmsvideo:screen-palette isa.wmsvideo:screen-x isa.wmsvideo:screen-y
          isa.wmsvideo:screen-rgb isa.wmsvideo:screen-step isa.wmsvideo:screen-insn isa.wmsvideo:+screen-steps+
          isa.wmsvideo:+memory-bytes+))

(declaim (type isa.wmsvideo:screen *screen*))
(defvar *screen* (isa.wmsvideo:make-screen))
(define-decoder screen-number isa.wmsvideo:screen)
(defconstant +picture+ #x100000 "where the graph's memory is")

(defun old-expand-3 (v) (declare (type u32 v)) (logior (ash v 5) (ash v 2) (ash v -1)))
(defun old-expand-2 (v) (declare (type u32 v)) (logior (ash v 6) (ash v 4) (ash v 2) v))
(defun old-pixel (x y)
  (declare (type u32 x y))
  (let* ((b (aref (screen-memory *screen*) (logior (ash (ash x -1) 8) (logand y 255))))
         (idx (if (= (logand x 1) 0) (ash b -4) (logand b 15)))
         (c (aref (screen-palette *screen*) idx)))
    (declare (type u32 b idx c))
    (logior (ash (old-expand-3 (logand c 7)) 16) (ash (old-expand-3 (logand (ash c -3) 7)) 8)
            (old-expand-2 (logand (ash c -6) 3)))))

(defmacro screen-byte (memory place)
  "a byte of video RAM, or of the palette, which is after it"
  (if (core::same-name-p memory 'memory)
      `(judge-byte (grv "add" (grv "const" :imm +picture+) ,place))
      `(judge-byte (grv "add" (grv "const" :imm (+ +picture+ +memory-bytes+)) ,place))))
(define-pixel-nodes screen-nodes isa.wmsvideo:screen :read screen-byte)
(defvar *screen-nodes* (make-array (pixel-registers screen-nodes) :element-type 'u32 :initial-element 0))
(defun screen-graph ()
  "the program's graph -> the colour's node"
  (pixel-begin)
  (setf (aref *screen-nodes* (pixel-register screen-nodes x)) (judge-x)
        (aref *screen-nodes* (pixel-register screen-nodes y)) (judge-y))
  (dotimes (k +screen-steps+) (screen-nodes (screen-insn k) *screen-nodes*))
  (unless (= *pixel-why* 0) (host-write-string "wmsvideo: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
  (aref *screen-nodes* (pixel-register screen-nodes rgb)))

(defun screen-made (x y)
  (declare (type u32 x y))
  (setf (screen-x *screen*) x (screen-y *screen*) y)
  (dotimes (k +screen-steps+)
    (let ((w (screen-insn k)))
      (declare (type u32 w))
      (unless (judge-left-out-p (wrap 32 (screen-number w))) (screen-step *screen* w))))
  (screen-rgb *screen*))

(defun random-picture ()
  (dotimes (i +memory-bytes+)
    (let ((b (logand (judge-random) 255)))
      (setf (aref (screen-memory *screen*) i) b)
      (mem-write 8 (+ +picture+ i) b)))
  (dotimes (i 16)
    (let ((b (logand (judge-random) 255)))
      (setf (aref (screen-palette *screen*) i) b)
      (mem-write 8 (+ +picture+ +memory-bytes+ i) b)))
  nil)

;; *SCREEN-STATES* and *SCREEN-LINES*: few.lisp or all.lisp, loaded before
(define-judge wmsvideo-judge :size (304 256) :states *screen-states* :lines *screen-lines*
  :state ((random-picture))
  :say ()
  :today ((x y) (old-pixel x y))
  :made ((x y) (screen-made x y))
  :graph ((screen-graph))
  :without (length (isa-insn-list 'isa.wmsvideo:screen)))

(define-entry main "main" ()
  (if (= (wmsvideo-judge) 0) 0 1))
