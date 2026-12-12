;;;; show.lisp - Dreamcast PVR2 framebuffer through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dc)

(define-picture-show dc-show (dc-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))
