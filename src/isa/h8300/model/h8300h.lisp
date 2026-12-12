;;;; h8300h.lisp - the Hitachi H8/300H (24-bit advanced addressing, 32-bit ER0-ER7, CCR).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(defmodel h8300h :family h8300
  :doc "Hitachi H8/300H: 24-bit advanced address space, 32-bit ER0-ER7, CCR"
  :level 2
  :addr-bits 24
  :addr-mask #xFFFFFF
  :reg-bits 32
  :has-exr nil
  :has-mac nil
  :has-vbr nil
  :features (:h8h))
(defisa h8300h :width 32 :endian :big :state h8-cpu :doc "H8/300H, the model h8300h")
