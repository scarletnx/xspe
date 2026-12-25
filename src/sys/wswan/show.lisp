;;;; show.lisp - Bandai WonderSwan display through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wswan)

(define-picture-show wswan-show (wswan-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
