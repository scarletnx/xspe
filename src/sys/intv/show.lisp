;;;; show.lisp - Mattel Intellivision screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.intv)

(define-picture-show intv-show (intv-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
