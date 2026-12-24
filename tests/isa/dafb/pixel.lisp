;;;; pixel.lisp - a pixel of the Quadra 800 from one text (src/isa/dafb/pixel.lisp), against the text before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random states, every depth and the disabled display, every stride and start,
;;;; past VRAM's end too, and every line and dot: OLD-PIXEL, a dot as src/sys/mac/quadra800 drew its frames before it had
;;;; these rules, the instructions run by SCREEN-STEP, and their graph (DEFINE-PIXEL-NODES). Each instruction left out in
;;;; turn is missed.

(in-package :isel)

(import '(isa.dafb:screen-memory isa.dafb:screen-palette isa.dafb:screen-x isa.dafb:screen-y isa.dafb:screen-stride
          isa.dafb:screen-limit isa.dafb:screen-rgb isa.dafb:screen-step isa.dafb:screen-insn isa.dafb:screen-bytes
          isa.dafb:+screen-steps+ isa.dafb:+off+ isa.dafb:+memory-words+))

(declaim (type isa.dafb:screen *screen*) (type u32 *depth* *stride* *limit*))
(defvar *screen* (isa.dafb:make-screen))
(defparameter *depth* 0)
(defparameter *stride* 0)
(defparameter *limit* 0 "VRAM's bytes from the start on")
(define-decoder screen-number isa.dafb:screen)
(defconstant +picture+ #x100000 "where the graph's memory is")

(defun old-byte (a)
  "the byte at A from the start on: 0 past VRAM's end"
  (declare (type u32 a))
  (if (< a *limit*) (logand (ash (aref (screen-memory *screen*) (ash a -2)) (- (* 8 (logand a 3)) 24)) 255) 0))

(defun old-five (p at)
  (declare (type u32 p at))
  (let ((v (logand (ash p (- at)) 31))) (declare (type u32 v)) (logior (ash v 3) (ash v -2))))

(defun old-pixel (x y)
  (declare (type u32 x y))
  (let ((row (* y *stride*)))
    (declare (type u32 row))
    (case *depth*
      (0 (if (= (logand (ash (old-byte (+ row (ash x -3))) (- (logand x 7) 7)) 1) 1) 0 #xFFFFFF))
      (1 (aref (screen-palette *screen*) (old-byte (+ row x))))
      (2 (let ((a (+ row (* x 2))))
           (declare (type u32 a))
           (let ((p (if (< (+ a 1) *limit*) (logior (ash (old-byte a) 8) (old-byte (+ a 1))) 0)))
             (declare (type u32 p))
             (logior (ash (old-five p 10) 16) (ash (old-five p 5) 8) (old-five p 0)))))
      (3 (let ((a (+ row (* x 4))))
           (declare (type u32 a))
           (if (< (+ a 3) *limit*) (logior (ash (old-byte (+ a 1)) 16) (ash (old-byte (+ a 2)) 8) (old-byte (+ a 3))) 0)))
      (t 0))))

(defmacro screen-word (memory place)
  "a word of VRAM from the start on, or a colour, which is after it"
  (if (core::same-name-p memory 'memory)
      `(judge-load (grv "add" (grv "const" :imm +picture+) (grv "shl" ,place (grv "const" :imm 2))))
      `(judge-load (grv "add" (grv "const" :imm (+ +picture+ #x100000)) (grv "shl" ,place (grv "const" :imm 2))))))
(define-pixel-nodes screen-nodes isa.dafb:screen :read screen-word)
(defvar *screen-nodes* (make-array (pixel-registers screen-nodes) :element-type 'u32 :initial-element 0))
(defun screen-graph ()
  "the program's graph -> the colour's node"
  (pixel-begin)
  (setf (aref *screen-nodes* (pixel-register screen-nodes x)) (judge-x)
        (aref *screen-nodes* (pixel-register screen-nodes y)) (judge-y)
        (aref *screen-nodes* (pixel-register screen-nodes stride)) (grv "const" :imm *stride*)
        (aref *screen-nodes* (pixel-register screen-nodes limit)) (grv "const" :imm *limit*))
  (dotimes (k +screen-steps+) (screen-nodes (screen-insn k *depth*) *screen-nodes*))
  (unless (= *pixel-why* 0) (host-write-string "dafb: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
  (aref *screen-nodes* (pixel-register screen-nodes rgb)))

(defun screen-made (x y)
  (declare (type u32 x y))
  (setf (screen-x *screen*) x (screen-y *screen*) y (screen-stride *screen*) *stride* (screen-limit *screen*) *limit*)
  (dotimes (k +screen-steps+)
    (let ((w (screen-insn k *depth*)))
      (declare (type u32 w))
      (unless (judge-left-out-p (wrap 32 (screen-number w))) (screen-step *screen* w))))
  (screen-rgb *screen*))

(defun random-picture ()
  (setq *depth* (judge-below 5)
        *stride* (case (judge-below 4) (0 (screen-bytes *depth* 640)) (1 (judge-below 4096)) (2 (judge-below 65536))
                   (t (+ (screen-bytes *depth* 640) (judge-below 5))))
        ;; the whole of VRAM, or its end near the lines that are drawn
        *limit* (case (judge-below 3) (0 (* 4 +memory-words+)) (1 (* 4 (+ 1 (judge-below +memory-words+))))
                  (t (* 4 (+ 1 (judge-below 2048))))))
  (dotimes (i +memory-words+)
    (let ((w (logand (judge-random) #xFFFFFFFF))))
      (declare (type u32 w))
      (setf (aref (screen-memory *screen*) i) w)
      (mem-write 32 (+ +picture+ (* 4 i)) w :le)))
  (dotimes (i 256)
    (let ((c (logand (judge-random) #xFFFFFF)))
      (setf (aref (screen-palette *screen*) i) c)
      (mem-write 32 (+ +picture+ #x100000 (* 4 i)) c :le)))
  nil)

;; *SCREEN-STATES* and *SCREEN-LINES*: few.lisp or all.lisp, loaded before
(define-judge dafb-judge :size (640 480) :states *screen-states* :lines *screen-lines*
  :state ((random-picture))
  :say ((host-write-string "  depth ") (host-write-udec *depth*) (host-write-string " stride ") (host-write-udec *stride*)
        (host-write-string " limit ") (host-write-udec *limit*) (host-newline))
  :today ((x y) (old-pixel x y))
  :made ((x y) (screen-made x y))
  :graph ((screen-graph))
  :without (length (isa-insn-list 'isa.dafb:screen)))

(define-entry main "main" ()
  (if (= (dafb-judge) 0) 0 1))
