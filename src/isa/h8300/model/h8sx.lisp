;;;; h8sx.lisp - the Renesas H8SX (32-bit addressing, ER0-ER7, EXR, MAC, VBR/SBR, extended ALU/moves).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(defmodel h8sx :family h8300
  :doc "Renesas H8SX: 32-bit addressing, ER0-ER7, CCR, EXR, MAC, VBR, SBR, extended shifts/mul/div/string"
  :level 4
  :addr-bits 32
  :addr-mask #xFFFFFFFF
  :reg-bits 32
  :has-exr t
  :has-mac t
  :has-vbr t
  :features (:h8h :h8s :h8sx))
(defisa h8sx :width 32 :endian :big :state h8-cpu :doc "H8SX, the model h8sx")
