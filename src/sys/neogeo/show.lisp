;;;; show.lisp - the Neo Geo's screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.neogeo)

(define-picture-show neogeo-show (neogeo-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
