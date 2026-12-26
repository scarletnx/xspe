;;;; nopixelpicture.lisp - DEFINE-PIXEL-PICTURE and DEFINE-PIXEL-DRAWS (pixelpicture.lisp, pixeldraws.lisp) for a GPU host without the compute rasterizer's calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-pixel-picture define-pixel-draws pixel-raster-open pixel-raster-open-memory pixel-picture-room pixel-picture-output pixel-picture-show)))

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
           (host-write-string "present: this GPU host has no compute rasterizer: the processor makes the picture") (host-newline))
         0))))

(defmacro define-pixel-draws ((name (state type) command) &rest description)
  (declare (ignore description))
  `(defun ,name (,state ,command from to)
     "2: this host draws no primitive from a machine's rules; the caller sends what the processor drew"
     (declare (type ,type ,state) (type u32 ,command) (type s32 from to) (ignore ,state ,command from to))
     2))
