;;;; h8300.lisp - the original Hitachi H8/300 (16-bit addresses, 16-bit R0-R7, CCR).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(defmodel h8300 :family h8300
  :doc "Hitachi H8/300: 16-bit address space, 16-bit R0-R7 (R0H/R0L..R7H/R7L), CCR"
  :level 1
  :addr-bits 16
  :addr-mask #xFFFF
  :reg-bits 16
  :has-exr nil
  :has-mac nil
  :has-vbr nil
  :features ())
(defisa h8300 :width 32 :endian :big :state h8-cpu :doc "H8/300, the model h8300")
