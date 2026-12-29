;;;; pixeldrop.lisp - a picture with more programs than the RSX has room for (src/present/pixelpicture.lisp, rsxpixel.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A chip of the test's own whose instruction holds a number, so that each number is another program: 150 of them, one or
;;;; two a picture, more than the RSX's 64. Each picture is the card's, and is the processor's in every pixel; the program
;;;; that no picture used for longest goes, and one that every picture has is never made again.

(defpackage :pixel-drop-test (:use :cl :core :lib :present))
(in-package :pixel-drop-test)

(defstruct (dye (:conc-name dye-))
  (cells (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (16)))
  (x 0 :type u32) (y 0 :type u32) (tone 0 :type u32) (rgb 0 :type u32))
(defregs dye
  (cells :count 16 :width 8) (x :width 5 :storage 32) (y :width 4 :storage 32) (tone :width 8 :storage 32) (rgb :width 24 :storage 32))
(defisa dye :width 16 :word 16 :state dye :doc "the test's chip")
(definsn dye tint "00000000 k:8" (:doc "a cell, the line's tone, and the instruction's own number")
  (set-reg rgb (logior (ash (reg cells (logand (+ (reg x) k) 15)) 16) (ash (logxor (reg tone) k) 8) k)))
(define-executor dye-step dye :illegal dye-illegal)
(defun dye-illegal (cpu insn) (declare (type dye cpu) (type (unsigned-byte 16) insn) (ignore cpu insn)) nil)

(in-package :isel)
(macrolet ((nodes () (written-pixel-nodes 'core::dye-nodes 'pixel-drop-test::dye))) (nodes))
(in-package :pixel-drop-test)

(declaim (type u32 *number* *line*))
(defparameter *number* 0)
(defparameter *line* 0)
;; the upper half of each picture has the program 0, the lower half the picture's own
(define-picture-rows dye-rows
  :isa dye :step dye-step :state (make-dye) :size (32 16) :x x :y y :colour rgb
  :program (1 k (if (< *line* 8) 0 *number*)) :values ((tone (* 9 *line*))) :memories ((cells 16 i (wrap 32 (+ (* 13 i) 5)))))
(define-pixel-picture dye-picture :nodes core::dye-nodes :rows dye-rows)
(define-picture-hash dye-hash #x100020 (x y) (dye-rows-pixel x y))

(define-entry main "main" ()
  (let ((made 0) (differ 0))
    (declare (type u32 made differ))
    (if (/= (present-open 32 16 2) 0)
        (progn (host-write-string "SKIP: no device") (host-newline))
        (progn
          ;; 0 to 149, then the first ones again, which are gone, and the last ones, which are there
          (dotimes (i 160)
            (setq *number* (cond ((< i 150) i) ((< i 155) (- i 150)) (t (- i 10))))
            (dotimes (y 16) (setq *line* y) (dye-rows-line y))
            (setq *picture-hash-made* 0 *picture-hash-due* 1)
            (when (= (dye-picture) 1)
              (incf made)
              (when (/= *picture-hash-made* (dye-hash)) (incf differ))))
          (host-write-string "pictures 160, made ") (host-write-udec made) (host-write-string ", differ ") (host-write-udec differ) (host-newline)
          (present-raster-status)
          (present-close))))
  0)
