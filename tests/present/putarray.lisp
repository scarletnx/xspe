;;;; putarray.lisp - an array copied to the upload memory two words a call (raster.lisp, PRESENT-RASTER-PUT-ARRAY).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host here is a model: the words by their offsets, and how many each call brought.

(in-package :present)

(defparameter *put* nil)
(defparameter *put-calls* nil)
(defun model-put32 (at v) (push (cons at v) *put*) (push 1 *put-calls*) nil)
(defun model-put32x2 (at a b) (push (cons at a) *put*) (push (cons (+ at 4) b) *put*) (push 2 *put-calls*) nil)
(setf (symbol-function 'host-vkp-put32) #'model-put32
      (symbol-function 'host-vkp-put32x2) #'model-put32x2)

(defparameter *wrong* 0)
(defun check (what got want)
  (unless (equal got want) (incf *wrong*))
  (format t "~A ~A~@[: got ~A~]~%" (if (equal got want) "ok   " "WRONG") what (if (equal got want) nil got)))

(defparameter *words* (make-array 8 :element-type '(unsigned-byte 32)
                                    :initial-contents '(#x01020304 #xF1F2F3F4 2 3 4 5 6 #xFFFFFFFF)))

(defun copied (at count)
  "the words written, in order, and the calls"
  (setq *put* nil *put-calls* nil)
  (present-raster-put-array at *words* count)
  (list (reverse *put*) (reverse *put-calls*)))
(defun wanted (at count) (loop for i below count collect (cons (+ at (* 4 i)) (aref *words* i))))

(check "no word, no call" (copied 256 0) '(nil nil))
(check "one word alone" (copied 256 1) (list (wanted 256 1) '(1)))
(check "a pair, the first word at the lower address" (copied 256 2) '(((256 . #x01020304) (260 . #xF1F2F3F4)) (2)))
(check "seven words, the last alone" (copied 256 7) (list (wanted 256 7) '(2 2 2 1)))
(check "eight, from an offset that is no multiple of 8" (copied 260 8) (list (wanted 260 8) '(2 2 2 2)))
(format t "wrong ~A~%" *wrong*)
