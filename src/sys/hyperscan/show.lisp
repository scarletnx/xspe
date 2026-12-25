;;;; show.lisp - Mattel HyperScan SPG290 display picture through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.hyperscan)

(define-picture-show hs-show (hs-size) (x y) (logior (ash (hs-pixel x y) 8) #xFF))
