;;;; h8s.lisp - the Hitachi/Renesas H8S (24-bit addressing, ER0-ER7, EXR, MAC, LDM/STM, TAS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(defmodel h8s :family h8300
  :doc "Hitachi/Renesas H8S: 24-bit addressing, ER0-ER7, CCR, EXR, 42-bit MAC, LDM/STM, TAS"
  :level 3
  :addr-bits 24
  :addr-mask #xFFFFFF
  :reg-bits 32
  :has-exr t
  :has-mac t
  :has-vbr nil
  :features (:h8h :h8s))
(defisa h8s :width 32 :endian :big :state h8-cpu :doc "H8S, the model h8s")
