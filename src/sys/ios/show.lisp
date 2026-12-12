;;;; show.lisp - iOS 320x240 display picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ios)

(define-picture-show ios-show (ios-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
