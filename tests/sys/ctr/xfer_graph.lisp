;;;; xfer_graph.lisp - the graph of a transfer's pixel (DEFINE-PIXEL-NODES of src/isa/ctrxfer) against the formulas written out
;;;; and against the instructions run here (ctr_xfer_graph).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random set-ups, formats and source words: a pixel's three words are the source's
;;;; place, the output's place and the output pixel.  Each instruction left out in turn is missed.

(in-package :isel)

(import '(isa.ctrxfer:make-xfer-at isa.ctrxfer:make-xfer isa.ctrxfer:xfer-at-step isa.ctrxfer:xfer-step
          isa.ctrxfer:at-in-w isa.ctrxfer:at-out-w isa.ctrxfer:at-out-h isa.ctrxfer:at-bpp-in isa.ctrxfer:at-bpp-out
          isa.ctrxfer:at-skew isa.ctrxfer:at-hs isa.ctrxfer:at-vs isa.ctrxfer:at-x isa.ctrxfer:at-y isa.ctrxfer:at-src
          isa.ctrxfer:at-dst isa.ctrxfer:xf-raw0 isa.ctrxfer:xf-raw1 isa.ctrxfer:xf-raw2 isa.ctrxfer:xf-raw3
          isa.ctrxfer:xf-value))

(declaim (type isa.ctrxfer:xfer-at *at*) (type isa.ctrxfer:xfer *colour*) (type (simple-array u32 (8)) *program*)
         (type u32 *n* *in-fmt* *out-fmt* *linear* *flip* *tiled-out* *scaling*))
(defvar *at* (isa.ctrxfer:make-xfer-at))
(defvar *colour* (isa.ctrxfer:make-xfer))
;; words 0 and 1 the places, the others the colour's *N* words
(defvar *program* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *n* 0)
(defparameter *in-fmt* 0) (defparameter *out-fmt* 0) (defparameter *linear* 0) (defparameter *flip* 0)
(defparameter *tiled-out* 0) (defparameter *scaling* 0)

(define-decoder at-number isa.ctrxfer:xfer-at)
(define-decoder colour-number isa.ctrxfer:xfer)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +at-insns+ (length (isa-insn-list 'isa.ctrxfer:xfer-at))))

(defmacro no-memory (memory place) (declare (ignore place)) (error "a transfer's pixel reads no memory, ~S" memory))
(define-pixel-nodes at-nodes isa.ctrxfer:xfer-at :read no-memory)
(define-pixel-nodes colour-nodes isa.ctrxfer:xfer :read no-memory)

(defvar *at-nodes* (make-array (pixel-registers at-nodes) :element-type 'u32 :initial-element 0))
(defvar *colour-nodes* (make-array (pixel-registers colour-nodes) :element-type 'u32 :initial-element 0))

(defun random-state ()
  (let* ((in-w (+ 1 (judge-below 2048))) (out-w (+ 1 (judge-below 2048))) (out-h (+ 16 (judge-below 2048)))
         (taps 0))
    (declare (type u32 in-w out-w out-h taps))
    (setq *in-fmt* (judge-below 5) *out-fmt* (judge-below 5) *linear* (judge-below 2) *flip* (judge-below 2)
          *tiled-out* (judge-below 2) *scaling* (judge-below 3))
    (setq taps (ash 1 *scaling*))
    (setf (at-in-w *at*) in-w (at-out-w *at*) out-w (at-out-h *at*) out-h
          (at-bpp-in *at*) (isa.pica:pica-pixel-bytes *in-fmt*) (at-bpp-out *at*) (isa.pica:pica-pixel-bytes *out-fmt*)
          (at-skew *at*) (if (< (judge-below 2) 1) 0 (judge-below 65536))
          (at-hs *at*) (if (/= *scaling* 0) 1 0) (at-vs *at*) (if (= *scaling* 2) 1 0))
    (setf (aref *program* 0) (if (= *linear* 1) isa.ctrxfer:+src-linear+ isa.ctrxfer:+src-tiled+)
          (aref *program* 1) (logior (if (= *tiled-out* 1) isa.ctrxfer:+dst-tiled+ isa.ctrxfer:+dst-linear+) *flip*))
    (dotimes (k taps) (setf (aref *program* (+ 2 k)) (logior (+ isa.ctrxfer:+take+ (* 8 *in-fmt*)) k)))
    (setf (aref *program* (+ 2 taps)) (logior isa.ctrxfer:+average+ *scaling*)
          (aref *program* (+ 3 taps)) (+ isa.ctrxfer:+make+ (* 8 *out-fmt*)))
    (setq *n* (+ taps 2)))
  nil)

(defun set-register (number node)
  (declare (type u32 number node))
  (setf (aref *at-nodes* number) node)
  nil)

(defun xfer-graph ()
  "the program's graph -> the source place's node; the output's place and pixel are given as words 1 and 2"
  (pixel-begin)
  (macrolet ((at (file value) `(setf (aref *at-nodes* (pixel-register at-nodes ,file)) ,value)))
    (at in-w (pixel-const (at-in-w *at*))) (at out-w (pixel-const (at-out-w *at*))) (at out-h (pixel-const (at-out-h *at*)))
    (at bpp-in (pixel-const (at-bpp-in *at*))) (at bpp-out (pixel-const (at-bpp-out *at*))) (at skew (pixel-const (at-skew *at*)))
    (at hs (pixel-const (at-hs *at*))) (at vs (pixel-const (at-vs *at*))) (at x (judge-x)) (at y (judge-y)))
  (macrolet ((raw (file k) `(setf (aref *colour-nodes* (pixel-register colour-nodes ,file)) (judge-input ,k))))
    (raw raw0 0) (raw raw1 1) (raw raw2 2) (raw raw3 3))
  (at-nodes (aref *program* 0) *at-nodes*)
  (at-nodes (aref *program* 1) *at-nodes*)
  (dotimes (k *n*) (colour-nodes (aref *program* (+ 2 k)) *colour-nodes*))
  (unless (= *pixel-why* 0) (host-write-string "xfer: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
  (judge-give-node 1 (aref *at-nodes* (pixel-register at-nodes dst)))
  (judge-give-node 2 (aref *colour-nodes* (pixel-register colour-nodes value)))
  (aref *at-nodes* (pixel-register at-nodes src)))

(defun xfer-made (x y)
  (declare (type u32 x y))
  (setf (at-x *at*) x (at-y *at*) y (at-src *at*) 0 (at-dst *at*) 0 (xf-value *colour*) 0
        (xf-raw0 *colour*) (judge-in 0 x) (xf-raw1 *colour*) (judge-in 1 x) (xf-raw2 *colour*) (judge-in 2 x)
        (xf-raw3 *colour*) (judge-in 3 x))
  (dotimes (k 2)
    (let ((w (aref *program* k)))
      (unless (judge-left-out-p (wrap 32 (at-number w))) (xfer-at-step *at* w))))
  (dotimes (k *n*)
    (let ((w (aref *program* (+ 2 k))))
      (unless (judge-left-out-p (wrap 32 (+ +at-insns+ (colour-number w)))) (xfer-step *colour* w))))
  (judge-give 1 (at-dst *at*))
  (judge-give 2 (xf-value *colour*))
  (at-src *at*))

(defun formula-pixel (x y)
  "the places and the pixel by the transfer's formulas (src/isa/pica/format.lisp has the tiles and the formats)"
  (declare (type u32 x y))
  (let* ((in-w (at-in-w *at*)) (out-w (at-out-w *at*)) (bpp (at-bpp-in *at*)) (bpp-out (at-bpp-out *at*))
         (ix (ash x (at-hs *at*))) (iy (ash y (at-vs *at*))) (oy (if (= *flip* 1) (- (at-out-h *at*) y 1) y))
         (taps (ash 1 *scaling*)) (r 0) (g 0) (b 0) (a 0))
    (declare (type u32 in-w out-w bpp bpp-out ix iy oy taps r g b a))
    (dotimes (i taps)
      (let ((c (isa.pica:pica-pixel-decode *in-fmt* (judge-in i x))))
        (declare (type u32 c))
        (setq r (+ r (ldb (byte 8 0) c)) g (+ g (ldb (byte 8 8) c)) b (+ b (ldb (byte 8 16) c)) a (+ a (ldb (byte 8 24) c)))))
    (judge-give 1 (wrap 32 (+ (at-skew *at*) (if (= *tiled-out* 1) (isa.pica:pica-tile8-offset x oy out-w bpp-out)
                                                 (* (+ x (* oy out-w)) bpp-out)))))
    (judge-give 2 (isa.pica:pica-pixel-encode *out-fmt* (isa.pica:pica-rgba (floor r taps) (floor g taps) (floor b taps) (floor a taps))))
    (if (= *linear* 1) (wrap 32 (* (+ ix (* iy in-w)) bpp)) (isa.pica:pica-tile8-offset ix iy in-w bpp))))

(define-judge xfer-judge :size (64 16) :states 96 :lines 4 :words 3
  :state ((random-state))
  :line ((y) (dotimes (x 64) (dotimes (k 4) (setf (judge-in k x) (wrap 32 (judge-random))))))
  :say ((host-write-string "  formats ") (host-write-udec *in-fmt*) (host-write-string " ") (host-write-udec *out-fmt*) (host-newline))
  :today ((x y) (formula-pixel x y))
  :made ((x y) (xfer-made x y))
  :graph ((xfer-graph))
  :without (+ +at-insns+ (length (isa-insn-list 'isa.ctrxfer:xfer))))

(define-entry main "main" () (if (= (xfer-judge) 0) 0 1))
