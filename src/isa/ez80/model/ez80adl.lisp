;;;; ez80adl.lisp - Zilog eZ80 model resetting in 24-bit ADL mode (default).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ez80)

(defmodel ez80adl :family ez80 :isa ez80 :endian :little
  :doc "Zilog eZ80 resetting in 24-bit ADL mode (SPL active, 24-bit PC/addresses)"
  :features (:ez80 :adl-reset))
