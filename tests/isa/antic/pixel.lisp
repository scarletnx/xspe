;;;; pixel.lisp - a dot of a line of the Atari 800 from one text (src/isa/antic/pixel.lisp), against the text before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random memory and colours, every kind of line, every address of its bytes and of its
;;;; character set, past the memory's end too, every scan line of a row and every dot: OLD-PIXEL, a dot as src/sys/atari800
;;;; drew its lines before it had these rules, the instructions run by SCREEN-STEP, and their graph (DEFINE-PIXEL-NODES).
;;;; Each instruction left out in turn is missed.

(in-package :isel)

(import '(isa.antic:screen-memory isa.antic:screen-hues isa.antic:screen-colours isa.antic:screen-x isa.antic:screen-kind
          isa.antic:screen-scan isa.antic:screen-row isa.antic:screen-glyphs isa.antic:screen-rgb isa.antic:screen-step
          isa.antic:screen-insn isa.antic:+screen-steps+ isa.antic:*hue-weights*))

(declaim (type isa.antic:screen *screen*) (type u32 *kind* *scan* *row* *glyphs*))
(defvar *screen* (isa.antic:make-screen))
(defparameter *kind* 0)
(defparameter *scan* 0)
(defparameter *row* 0)
(defparameter *glyphs* 0)
(define-decoder screen-number isa.antic:screen)
(defconstant +picture+ #x100000 "where the graph's memory is")

(defun old-byte (a) (declare (type u32 a)) (aref (screen-memory *screen*) (logand a #xFFFF)))

(defun old-colour (col)
  (declare (type u32 col))
  (let* ((hue (ash col -4))
         (lum (logand (ash col -1) 7))
         (scale (+ (* lum 32) 24)))
    (declare (type u32 hue lum scale))
    (if (and (= hue 0) (= lum 0))
        0
        (let ((r (min 255 (ash (* (aref *hue-weights* (* hue 3)) scale) -7)))
              (g (min 255 (ash (* (aref *hue-weights* (+ (* hue 3) 1)) scale) -7)))
              (b (min 255 (ash (* (aref *hue-weights* (+ (* hue 3) 2)) scale) -7))))
          (declare (type u32 r g b))
          (logior (ash r 16) (ash g 8) b)))))

(defun old-pixel (x)
  (declare (type u32 x))
  (let ((bx (ash x -3)) (p (logand x 7)))
    (declare (type u32 bx p))
    (old-colour
     (aref (screen-colours *screen*)
           (case *kind*
             (1 (let* ((ch (old-byte (+ *scan* bx)))
                       (glyph (old-byte (+ *glyphs* (* (logand ch 127) 8) *row*)))
                       (bit-on (logbitp (- 7 p) glyph))
                       (lit (if (logbitp 7 ch) (not bit-on) bit-on)))
                  (declare (type u32 ch glyph))
                  (if lit 2 3)))
             (2 (logand (ash (old-byte (+ *scan* bx)) (- (- 6 (* (ash p -1) 2)))) 3))
             (3 (if (logbitp (- 7 p) (old-byte (+ *scan* bx))) 2 3))
             (t 0))))))

(defmacro screen-byte (memory place)
  "a byte of the memory, of the hues' weights or of the colour registers, which are after it"
  (cond ((core::same-name-p memory 'memory) `(judge-byte (grv "add" (grv "const" :imm +picture+) ,place)))
        ((core::same-name-p memory 'hues) `(judge-byte (grv "add" (grv "const" :imm (+ +picture+ #x10000)) ,place)))
        (t `(judge-byte (grv "add" (grv "const" :imm (+ +picture+ #x10040)) ,place)))))
(define-pixel-nodes screen-nodes isa.antic:screen :read screen-byte)
(defvar *screen-nodes* (make-array (pixel-registers screen-nodes) :element-type 'u32 :initial-element 0))
(defun screen-graph ()
  "the program's graph -> the colour's node"
  (pixel-begin)
  (setf (aref *screen-nodes* (pixel-register screen-nodes x)) (judge-x)
        (aref *screen-nodes* (pixel-register screen-nodes kind)) (grv "const" :imm *kind*)
        (aref *screen-nodes* (pixel-register screen-nodes scan)) (grv "const" :imm *scan*)
        (aref *screen-nodes* (pixel-register screen-nodes row)) (grv "const" :imm *row*)
        (aref *screen-nodes* (pixel-register screen-nodes glyphs)) (grv "const" :imm *glyphs*))
  (dotimes (k +screen-steps+) (screen-nodes (screen-insn k *kind*) *screen-nodes*))
  (unless (= *pixel-why* 0) (host-write-string "antic: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
  (aref *screen-nodes* (pixel-register screen-nodes rgb)))

(defun screen-made (x)
  (declare (type u32 x))
  (setf (screen-x *screen*) x (screen-kind *screen*) *kind* (screen-scan *screen*) *scan* (screen-row *screen*) *row*
        (screen-glyphs *screen*) *glyphs*)
  (dotimes (k +screen-steps+)
    (let ((w (screen-insn k *kind*)))
      (declare (type u32 w))
      (unless (judge-left-out-p (wrap 32 (screen-number w))) (screen-step *screen* w))))
  (screen-rgb *screen*))

(defun random-picture ()
  (setq *kind* (judge-below 4)
        *scan* (if (= (judge-below 3) 0) (- #x10000 (judge-below 40)) (judge-below #x10000))
        *row* (judge-below 8)
        *glyphs* (if (= (judge-below 3) 0) #xFC00 (ash (judge-below 64) 10)))
  (dotimes (i #x10000)
    (let ((b (logand (judge-random) 255)))
      (setf (aref (screen-memory *screen*) i) b)
      (mem-write 8 (+ +picture+ i) b)))
  (dotimes (i 48)
    (setf (aref (screen-hues *screen*) i) (aref *hue-weights* i))
    (mem-write 8 (+ +picture+ #x10000 i) (aref *hue-weights* i)))
  (dotimes (i 4)
    ;; black's two bytes often: a hue and a luminance of 0
    (let ((b (if (= (judge-below 4) 0) (judge-below 2) (logand (judge-random) 255))))
      (declare (type u32 b))
      (setf (aref (screen-colours *screen*) i) b)
      (mem-write 8 (+ +picture+ #x10040 i) b)))
  nil)

;; *SCREEN-STATES* and *SCREEN-LINES*: few.lisp or all.lisp, loaded before
(define-judge antic-judge :size (320 192) :states *screen-states* :lines *screen-lines*
  :state ((random-picture))
  :say ((host-write-string "  kind ") (host-write-udec *kind*) (host-write-string " scan ") (host-write-udec *scan*)
        (host-write-string " row ") (host-write-udec *row*) (host-write-string " glyphs ") (host-write-udec *glyphs*) (host-newline))
  :today ((x y) (old-pixel x))
  :made ((x y) (screen-made x))
  :graph ((screen-graph))
  :without (length (isa-insn-list 'isa.antic:screen)))

(define-entry main "main" ()
  (if (= (antic-judge) 0) 0 1))
