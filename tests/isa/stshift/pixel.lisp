;;;; pixel.lisp - a pixel of the Atari ST from one text (src/isa/stshift/pixel.lisp), against the text before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random states, every mode, the colours, both inversions, and every line and dot
;;;; of the picture: OLD-PIXEL, a dot as src/sys/st drew its lines before it had these rules, the instructions run by
;;;; SCREEN-STEP, and their graph (DEFINE-PIXEL-NODES). Each instruction left out in turn is missed.

(in-package :isel)

(import '(isa.stshift:screen-memory isa.stshift:screen-palette isa.stshift:screen-x isa.stshift:screen-y
          isa.stshift:screen-inverse isa.stshift:screen-rgb isa.stshift:screen-step isa.stshift:screen-insn
          isa.stshift:+screen-steps+ isa.stshift:+window-words+))

(declaim (type isa.stshift:screen *screen*) (type u32 *mode*))
(defvar *screen* (isa.stshift:make-screen))
(defparameter *mode* 0)
(define-decoder screen-number isa.stshift:screen)
(defconstant +picture+ #x10000 "where the graph's memory is")

(defun old-expand (c)
  (declare (type u32 c))
  (let ((v (logand c 7)))
    (declare (type u32 v))
    (logior (ash v 5) (ash v 2) (ash v -1))))
(defun old-rgb (entry)
  (declare (type u32 entry))
  (logior (ash (old-expand (logand (ash entry -8) 7)) 16) (ash (old-expand (logand (ash entry -4) 7)) 8)
          (old-expand (logand entry 7))))

(defun old-word (w) (declare (type u32 w)) (aref (screen-memory *screen*) (logand w (- +window-words+ 1))))
(defun old-dot (w k) (declare (type u32 w k)) (logand (ash (old-word w) (the s32 (- (the s32 k) 15))) 1))

(defun old-pixel (x y)
  (declare (type u32 x y))
  (cond
    ((= *mode* 0)
     (let ((off (+ (* (floor y 2) 80) (* (floor x 32) 4))) (k (floor (mod x 32) 2)))
       (declare (type u32 off k))
       (old-rgb (aref (screen-palette *screen*)
                      (logior (old-dot off k) (ash (old-dot (+ off 1) k) 1)
                              (ash (old-dot (+ off 2) k) 2) (ash (old-dot (+ off 3) k) 3))))))
    ((= *mode* 1)
     (let ((off (+ (* (floor y 2) 80) (* (floor x 16) 2))) (k (mod x 16)))
       (declare (type u32 off k))
       (old-rgb (aref (screen-palette *screen*) (logior (old-dot off k) (ash (old-dot (+ off 1) k) 1))))))
    (t
     (let ((bit (old-dot (+ (* y 40) (floor x 16)) (mod x 16)))
           (inv (logand (aref (screen-palette *screen*) 0) 1)))
       (declare (type u32 bit inv))
       (if (= inv 0)
           (if (= bit 1) #x000000 #xFFFFFF)
           (if (= bit 1) #xFFFFFF #x000000))))))

(defmacro screen-word (memory place)
  "a 16-bit word of the frame, or of the colours, which are after it"
  (let ((base (if (core::same-name-p memory 'memory) 0 (* 2 +window-words+))))
    `(let ((at (grv "add" (grv "const" :imm (+ +picture+ ,base)) (grv "shl" ,place (grv "const" :imm 1)))))
       (grv "and" (grv "shr" (judge-load at) (grv "shl" (grv "and" at (grv "const" :imm 2)) (grv "const" :imm 3)))
            (grv "const" :imm #xFFFF)))))
(define-pixel-nodes screen-nodes isa.stshift:screen :read screen-word)
(defvar *screen-nodes* (make-array (pixel-registers screen-nodes) :element-type 'u32 :initial-element 0))
(defun screen-graph ()
  "the program's graph -> the colour's node"
  (pixel-begin)
  (setf (aref *screen-nodes* (pixel-register screen-nodes x)) (judge-x)
        (aref *screen-nodes* (pixel-register screen-nodes y)) (judge-y)
        (aref *screen-nodes* (pixel-register screen-nodes inverse)) (grv "const" :imm (screen-inverse *screen*)))
  (dotimes (k +screen-steps+)
    (let ((w (screen-insn k *mode*)))
      (declare (type u32 w))
      (screen-nodes w *screen-nodes*)))
  (unless (= *pixel-why* 0) (host-write-string "stshift: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
  (aref *screen-nodes* (pixel-register screen-nodes rgb)))

(defun screen-made (x y)
  (declare (type u32 x y))
  (setf (screen-x *screen*) x (screen-y *screen*) y)
  (dotimes (k +screen-steps+)
    (let ((w (screen-insn k *mode*)))
      (declare (type u32 w))
      (unless (judge-left-out-p (wrap 32 (screen-number w))) (screen-step *screen* w))))
  (screen-rgb *screen*))

(defun random-picture ()
  (setq *mode* (judge-below 4))
  (dotimes (i +window-words+)
    (let ((w (judge-below #x10000)))
      (setf (aref (screen-memory *screen*) i) w)
      (mem-write 16 (+ +picture+ (* 2 i)) w :le)))
  (dotimes (i 16)
    (let ((c (logand (judge-below #x10000) #x0777)))
      (setf (aref (screen-palette *screen*) i) c)
      (mem-write 16 (+ +picture+ (* 2 (+ +window-words+ i))) c :le)))
  (setf (screen-inverse *screen*) (logand (aref (screen-palette *screen*) 0) 1))
  nil)

;; *SCREEN-STATES* and *SCREEN-LINES*: few.lisp or all.lisp, loaded before
(define-judge stshift-judge :size (640 400) :states *screen-states* :lines *screen-lines*
  :state ((random-picture))
  :say ((host-write-string "  mode ") (host-write-udec *mode*) (host-newline))
  :today ((x y) (old-pixel x y))
  :made ((x y) (screen-made x y))
  :graph ((screen-graph))
  :without (length (isa-insn-list 'isa.stshift:screen)))

(define-entry main "main" ()
  (if (= (stshift-judge) 0) 0 1))
