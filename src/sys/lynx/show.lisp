;;;; show.lisp - Atari Lynx 160x102 12-bit RGB LCD display through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.lynx)

(define-picture-show lynx-show (lynx-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
