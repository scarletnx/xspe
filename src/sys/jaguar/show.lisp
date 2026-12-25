;;;; show.lisp - Jaguar 320x240 display picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.jaguar)

(define-picture-show jaguar-show (jaguar-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF)
  :nodes core::tomvid-screen-nodes :rows tom-rows)
