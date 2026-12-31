;;;; nopixelpicture.lisp - DEFINE-PIXEL-PICTURE (pixelpicture.lisp) where the processor makes the picture (pixels.cmake).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-pixel-picture pixel-raster-open pixel-raster-open-memory pixel-picture-room pixel-picture-output pixel-picture-show)))

(declaim (type u32 *pixel-raster*))
(defparameter *pixel-raster* 0 "1 when it was said")

(defun pixel-raster-open () nil)
(defun pixel-raster-open-memory (width height bits) (declare (type u32 width height bits) (ignore width height bits)) -2)
(defun pixel-picture-room (bytes) (declare (type u32 bytes) (ignore bytes)) 0)
(defun pixel-picture-output (w h) (declare (type u32 w h) (ignore w h)) 0)
(defun pixel-picture-show (image w h) (declare (type u32 image w h) (ignore image w h)) nil)

(defmacro define-pixel-picture (name &rest description)
  (declare (ignore description))
  (let ((prepare (intern (format nil "~A-PREPARE" name)))
        (ready (intern (format nil "~A-READY-P" name)))
        (draw (intern (format nil "~A-DRAW" name))))
    `(progn
       (defun ,prepare () 0)
       (defun ,ready () 0)
       (defun ,draw (image y-off)
         (declare (type u32 image y-off) (ignore image y-off))
         0)
       (defun ,name ()
         "0: this host makes no picture from a machine's rules, the caller shows the processor's; said once"
         (when (and (= *pixel-raster* 0) (= (pr-open *present*) 1))
           (setq *pixel-raster* 1)
           (host-write-string "present: no card and no SPU runs the graphs of this GPU host: the processor makes the picture") (host-newline))
         0))))
