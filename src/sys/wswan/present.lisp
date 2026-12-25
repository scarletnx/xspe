;;;; present.lisp - Bandai WonderSwan 224x144 / 144x224 picture hashing and presenter hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wswan)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun wswan-size ()
  (if (= *ws-vertical* 0)
      (+ +ws-w+ (ash +ws-h+ 16))
      (+ +ws-h+ (ash +ws-w+ 16))))

(defun screen-pixel (x y)
  (declare (type u32 x y))
  (let ((w (if (= *ws-vertical* 0) +ws-w+ +ws-h+)))
    (declare (type u32 w))
    (mem-read 32 (+ +screen+ (* 4 (+ x (* y w)))) :le)))

(define-picture-hash wswan-frame-hash (wswan-size) (x y) (screen-pixel x y))

(declaim (notinline wswan-show))
(defun wswan-show () nil)

(defun wswan-frame ()
  (picture-frame-end *frames* 1 wswan-show *hash-every* wswan-frame-hash (wswan-size))
  nil)
