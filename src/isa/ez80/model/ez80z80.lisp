;;;; ez80z80.lisp - Zilog eZ80 model resetting in 16-bit Z80-compatible mode.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ez80)

(defmodel ez80z80 :family ez80 :isa ez80 :endian :little
  :doc "Zilog eZ80 resetting in 16-bit Z80 mode (SPS active, MBASE upper byte)"
  :features (:ez80 :z80-reset))
