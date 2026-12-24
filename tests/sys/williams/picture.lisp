;;;; picture.lisp - random states of the Williams board's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.williams)

(define-picture-states williams-picture-state
  :size (304 256) :states 12
  :state ((k)
          (wms-video-reset)
          (dotimes (i 16) (wms-bus-write8 (+ #xC000 i) (logand (random-bits) 255)))
          (dotimes (a #x9800) (wms-bus-write8 a (logand (random-bits) 255))))
  :line ((y)
         (when (= y 255) (wms-frame)))
  :pixel ((x y) (screen-pixel x y)))
