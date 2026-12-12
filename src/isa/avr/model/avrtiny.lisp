;;;; avrtiny.lisp - AVRrc / AVRTINY reduced core model (16-bit LDS/STS, no LDD/STD, no MUL).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.avr)

(defmodel avrtiny :family avr :isa avr
  :doc "AVRTINY (AVRrc): reduced core with 16-bit LDS/STS and q=0 Y/Z indirect access"
  :features (:avr1200 :sram :brk :tiny))
