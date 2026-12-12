;;;; show.lisp - Xbox 360 display surface through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.x360)

(define-picture-show x360-show (x360-size) (x y) (logior (ash (x360-pixel x y) 8) #xFF))
