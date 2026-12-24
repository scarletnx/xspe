;;;; pixel.lisp - a pixel of the Amiga's bitplanes from one text (src/isa/denise/pixel.lisp), against the text before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random states, every count of planes, the colours, and every line and dot of the
;;;; picture: OLD-PIXEL, a dot as src/sys/amiga drew its lines before it had these rules, the instructions run by
;;;; SCREEN-STEP, and their graph (DEFINE-PIXEL-NODES). Each instruction left out in turn is missed.

(in-package :isel)

(import '(isa.denise:screen-memory isa.denise:screen-palette isa.denise:screen-x isa.denise:screen-y isa.denise:screen-rgb
          isa.denise:screen-step isa.denise:screen-insn isa.denise:+screen-steps+ isa.denise:+line-bytes+
          isa.denise:+plane-bytes+ isa.denise:+planes+))

(declaim (type isa.denise:screen *screen*) (type u32 *planes*))
(defvar *screen* (isa.denise:make-screen))
(defparameter *planes* 0 "how many are on: the rest are zero")
(define-decoder screen-number isa.denise:screen)
(defconstant +picture+ #x10000 "where the graph's memory is")

(defun old-rgb (c)
  (declare (type u32 c))
  (let ((r (ldb (byte 4 8) c)) (g (ldb (byte 4 4) c)) (b (ldb (byte 4 0) c)))
    (declare (type u32 r g b))
    (logior (ash (logior (ash r 4) r) 16) (ash (logior (ash g 4) g) 8) (logior (ash b 4) b))))

(defun old-pixel (x y)
  (declare (type u32 x y))
  (if (= *planes* 0)
      (old-rgb (aref (screen-palette *screen*) 0))
      (let ((bx (ash x -3)) (sh (- 7 (logand x 7))) (idx 0))
        (declare (type u32 bx sh idx))
        (dotimes (p +planes+)
          (let ((b (if (> *planes* p) (aref (screen-memory *screen*) (+ (* y +line-bytes+) (* p +plane-bytes+) bx)) 0)))
            (declare (type u32 b))
            (setq idx (logior idx (ash (ldb (byte 1 sh) b) p)))))
        (old-rgb (aref (screen-palette *screen*) idx)))))

(defmacro screen-word (memory place)
  "a byte of the fetched lines, or a 16-bit word of the colours, which are after them"
  (if (core::same-name-p memory 'memory)
      `(judge-byte (grv "add" (grv "const" :imm +picture+) ,place))
      `(let ((at (grv "add" (grv "const" :imm (+ +picture+ #x10000)) (grv "shl" ,place (grv "const" :imm 1)))))
         (grv "and" (grv "shr" (judge-load at) (grv "shl" (grv "and" at (grv "const" :imm 2)) (grv "const" :imm 3)))
              (grv "const" :imm #xFFFF)))))
(define-pixel-nodes screen-nodes isa.denise:screen :read screen-word)
(defvar *screen-nodes* (make-array (pixel-registers screen-nodes) :element-type 'u32 :initial-element 0))
(defun screen-graph ()
  "the program's graph -> the colour's node"
  (pixel-begin)
  (setf (aref *screen-nodes* (pixel-register screen-nodes x)) (judge-x)
        (aref *screen-nodes* (pixel-register screen-nodes y)) (judge-y))
  (dotimes (k +screen-steps+) (screen-nodes (screen-insn k) *screen-nodes*))
  (unless (= *pixel-why* 0) (host-write-string "denise: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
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
  (setq *planes* (judge-below 6))
  (dotimes (i 65536)
    ;; a plane that is off holds zeros
    (let ((v (if (< (floor (logand i 255) +plane-bytes+) *planes*) (judge-below 256) 0)))
      (declare (type u32 v))
      (setf (aref (screen-memory *screen*) i) v)
      (mem-write 8 (+ +picture+ i) v)))
  (dotimes (i 32)
    (let ((c (logand (judge-below #x10000) #x0FFF)))
      (setf (aref (screen-palette *screen*) i) c)
      (mem-write 16 (+ +picture+ #x10000 (* 2 i)) c :le)))
  nil)

;; *SCREEN-STATES* and *SCREEN-LINES*: few.lisp or all.lisp, loaded before
(define-judge denise-judge :size (320 256) :states *screen-states* :lines *screen-lines*
  :state ((random-picture))
  :say ((host-write-string "  planes ") (host-write-udec *planes*) (host-newline))
  :today ((x y) (old-pixel x y))
  :made ((x y) (screen-made x y))
  :graph ((screen-graph))
  :without (length (isa-insn-list 'isa.denise:screen)))

(define-entry main "main" ()
  (if (= (denise-judge) 0) 0 1))
