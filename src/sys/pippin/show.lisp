;;;; show.lisp - Apple Bandai Pippin TAOS picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pippin)

(define-picture-show pippin-show (pippin-size) (x y) (logior (ash (pippin-pixel x y) 8) #xFF))
