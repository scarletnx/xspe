;;;; pixelfail.lisp - a list that the RSX does not take (src/present/rsxpixel.lisp), and --picture-check (pixelpicture.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The reference RSX fails on purpose: once with a picture's draws, then with the draws of one picture and with the state
;;;; that the next one begins with. Each such picture is the processor's, is said and counted, and the RSX makes the first
;;;; one after it again, right in every pixel. At the end a wrong pixel is planted, which the comparison must find.

(defpackage :pixel-fail-test (:use :cl :core :lib :present))
(in-package :pixel-fail-test)

(defstruct (ink (:conc-name ink-))
  (cells (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (16)))
  (x 0 :type u32) (y 0 :type u32) (tone 0 :type u32) (rgb 0 :type u32))
(defregs ink
  (cells :count 16 :width 8) (x :width 5 :storage 32) (y :width 4 :storage 32) (tone :width 8 :storage 32) (rgb :width 24 :storage 32))
(defisa ink :width 16 :word 16 :state ink :doc "the test's chip")
(definsn ink blot "0000000000000001" (:doc "a cell and the line's tone")
  (set-reg rgb (logior (ash (reg cells (logand (+ (reg x) (reg y)) 15)) 16) (ash (reg tone) 8) (reg x))))
(define-executor ink-step ink :illegal ink-illegal)
(defun ink-illegal (cpu insn) (declare (type ink cpu) (type (unsigned-byte 16) insn) (ignore cpu insn)) nil)

(in-package :isel)
(macrolet ((nodes () (written-pixel-nodes 'core::ink-nodes 'pixel-fail-test::ink))) (nodes))

;; the lists that fail next
(in-package :present)
(declaim (type u32 *fail-lists*))
(defparameter *fail-lists* 0)
(defun rsxr-submit-buf (buf count)
  (declare (type (simple-array u32 (4096)) buf) (type u32 count))
  (cond ((= count 0) 0)
        ((> *fail-lists* 0) (setq *fail-lists* (- *fail-lists* 1)) -2)
        (t (rsxr-ref-exec-buf buf count))))
(in-package :pixel-fail-test)

(declaim (type u32 *picture* *line*))
(defparameter *picture* 0)
(defparameter *line* 0)
(define-picture-rows ink-rows
  :isa ink :step ink-step :state (make-ink) :size (32 16) :x x :y y :colour rgb
  :program (1 k 1) :values ((tone (logand 255 (+ (* 9 *line*) (* 31 *picture*))))) :memories ((cells 16 i (logand 255 (+ (* 13 i) *picture*)))))
(define-pixel-picture ink-picture :nodes core::ink-nodes :rows ink-rows)

(define-entry main "main" ()
  (if (/= (present-open 32 16 2) 0)
      (progn (host-write-string "SKIP: no device") (host-newline))
      (progn
        (setq *picture-check* 1)
        (dotimes (i 9)
          (setq *picture* i)
          (when (= i 2) (setq present::*fail-lists* 1))
          (when (= i 5) (setq present::*fail-lists* 2))
          (dotimes (y 16) (setq *line* y) (ink-rows-line y))
          (picture-check-begin (+ i 1))
          (when (= i 8)
            (ink-rows-finish)
            (setf (aref *ink-rows-picture* (+ (* 5 32) 7)) #x123456))
          (host-write-string "picture ") (host-write-udec (+ i 1)) (host-newline)
          (when (= (ink-picture) 0) (host-write-string "  by the processor") (host-newline)))
        (present::pixel-pictures-say)
        (present-close)))
  0)
