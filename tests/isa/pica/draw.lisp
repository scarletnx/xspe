;;;; draw.lisp - the reference PICA200's instructions (src/isa/pica/pixel.lisp) against the text they took the place of (before.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every word of memory is a number that its address alone gives, so that a wrong address reads another colour. Each
;;;; state is a colour buffer format with a word of bytes and a colour, and a texture format with any address, width and
;;;; texel. Then each instruction is left out in turn, and has one bit of what it wrote turned over, and each way of
;;;; reading beside the place is planted: 256 bytes off, half the memory off, the same place of another memory. Each
;;;; must be seen.

(defpackage :pica-draw-test
  (:use :cl :core :isa.pica)
  (:import-from :isa.pica #:pica-pix #:pica-pix-unassigned #:pica-pix-step #:pf #:pf-p #:pf-c #:pf-at #:pf-base #:pf-word #:pf-bytes
                #:pf-half #:pf-bx #:pf-by #:pf-raw))
(in-package :pica-draw-test)

(defconstant +states+ (if (boundp 'cl-user::*pica-states*) (symbol-value 'cl-user::*pica-states*) 600))
(declaim (type u64 *seed*) (type u32 *plant* *out* *fault*))
(defparameter *seed* 88172645463325252)
(defparameter *plant* 0 "0 none; 1 reads 256 bytes off, 2 half the memory off, 3 another memory")
(defparameter *out* 255 "the stage that is left out") (defparameter *fault* 255 "the stage whose result has a bit turned over")

(defun random-64 ()
  (let ((x *seed*))
    (declare (type u64 x))
    (setq x (logxor x (wrap 64 (ash x 13))) x (logxor x (ash x -7)) x (logxor x (wrap 64 (ash x 17))))
    (setq *seed* x)))
(defun below (n) (declare (type u32 n)) (wrap 32 (mod (ash (random-64) -20) n)))
(defun word () (wrap 32 (ash (random-64) -16)))

(defun isa.pica:pica-read32 (pa)
  (declare (type u32 pa))
  (let ((a (case *plant* (1 (logxor pa 256)) (2 (logxor pa #x04000000)) (3 (logxor pa #x80000000)) (otherwise pa))))
    (declare (type u32 a))
    (let ((h (wrap 32 (* (logxor a #x9E3779B9) #x2545F491))))
      (declare (type u32 h))
      (wrap 32 (* (logxor h (ash h -15)) #x6C078965)))))

;;; ---- the executor, with a stage left out or spoiled ----------------------------------------------

(define-executor step-of pica-pix :illegal pica-pix-unassigned :parts ((stage 8) (value 32)))

(defun isa.pica::pica-pix-step (p stage value)
  (declare (type pf p) (type u8 stage) (type u32 value))
  (unless (= stage *out*)
    (step-of p stage value)
    (when (= stage *fault*)
      (cond ((= stage 0) (setf (pf-base p) (logxor (pf-base p) 64)))
            ((= stage 1) (setf (pf-at p) (logxor (pf-at p) 1)))
            ((= stage 2) (setf (pf-word p) (logxor (pf-word p) 8)))
            ((and (>= stage 24) (< stage 30)) (setf (pf-raw p) (logxor (pf-raw p) 1)))
            ((= stage 41) (setf (aref (pf-c p) 3) (logxor (aref (pf-c p) 3) 1)))
            ((= stage 42) (setf (aref (pf-c p) 3) (logxor (aref (pf-c p) 3) 1)))
            (t (setf (aref (pf-c p) 0) (logxor (aref (pf-c p) 0) 1))))))
  nil)

;;; ---- a state, both ways --------------------------------------------------------------------------

(defun one-state ()
  "0 when the two texts give the same"
  (let* ((n (below 6)) (v (if (= (below 8) 0) 0 (word))) (c (word))
         (f (below 16)) (address (word)) (width (if (= (below 2) 0) (ash 8 (below 8)) (below 1100)))
         (x (if (= (below 16) 0) (word) (below 1100))) (y (if (= (below 16) 0) (word) (below 1100)))
         (bad 0))
    (declare (type u32 n v c f address width x y bad))
    (let ((now *plant*) (out *out*) (fault *fault*))
      (declare (type u32 now out fault))
      (setq *plant* 0 *out* 255 *fault* 255)
      (let ((decoded (pica-before:pica-pixel-decode n v)) (encoded (pica-before:pica-pixel-encode n c))
            (texel (pica-before:pica-texel address width f x y)))
        (declare (type u32 decoded encoded texel))
        (setq *plant* now *out* out *fault* fault)
        (unless (= decoded (pica-pixel-decode n v)) (setq bad (+ bad 1)))
        (unless (= encoded (pica-pixel-encode n c)) (setq bad (+ bad 1)))
        (unless (= texel (pica-texel address width f x y)) (setq bad (+ bad 1)))))
    bad))

(defun differ ()
  "the states that come out otherwise, the same states every time"
  (setq *seed* 88172645463325252)
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i +states+) (unless (= (one-state) 0) (setq n (+ n 1))))
    n))

(defun seen ()
  "1 when some state comes out otherwise"
  (setq *seed* 88172645463325252)
  (dotimes (i +states+) (unless (= (one-state) 0) (return-from seen 1)))
  0)

(defun say (name value) (host-write-string name) (host-write-udec value) (host-write-string (string #\Newline)))

(defun main ()
  (say "states that differ: " (differ))
  (let ((stages #(0 1 2 16 17 18 19 20 21 24 25 26 27 28 29 32 33 34 35 36 37 38 40 41 42))
        (planted 0) (found 0))
    (declare (type u32 planted found))
    (dotimes (i (length stages))
      (let ((s (aref stages i)))
        (declare (type u32 s))
        (dotimes (kind 2)
          ;; a stage that writes nothing but zeroes, left out, leaves the colour before it: the formats that are none
          (setq *out* (if (= kind 0) s 255) *fault* (if (= kind 1) s 255) planted (+ planted 1))
          (if (= (seen) 1) (setq found (+ found 1)) (say (if (= kind 0) "not seen without stage " "not seen with a bit turned in stage ") s)))))
    (setq *out* 255 *fault* 255)
    (dotimes (i 3)
      (setq *plant* (+ i 1) planted (+ planted 1))
      (if (= (seen) 1) (setq found (+ found 1)) (say "not seen reading beside, way " *plant*)))
    (setq *plant* 0)
    (say "planted: " planted)
    (say "found: " found))
  nil)
