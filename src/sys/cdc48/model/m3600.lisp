;;;; m3600.lisp - CDC 3600 48-bit banked mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 3600: 48-bit scientific mainframe, up to 256K words (8 x 32K banks),
;;;; OB/IB bank registers and storage protect bounds, 6 buffered channels,
;;;; card reader, console typewriter, and CDC peripherals ([C3600RM]).

(in-package :sys.cdc48)

(defmodel m3600 :family cdc48hw :role :machine
  :doc "CDC 3600 (48-bit, 256K banked core, 6 channels, cards, console TTY, CDC peripherals)"
  :features (:cdc3000 :cdc3600 :word48 :banked :cards :cdcchan :cdc6681 :cdccon :ttysimh)
  :word-bits 48
  :mwords 262144
  :channels 6
  :usec 2)
