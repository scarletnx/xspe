;;;; cp1610.lisp - General Instrument CP1610 CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; General Instrument CP1610 (CP1600 family) 16-bit microprocessor with 10-bit
;;;; instruction words ("decles"), 16-bit word-addressed memory space, SDBD double-byte
;;;; data prefix, and INTRM maskable interrupt input ([GI-CP1600], [MAME]).

(in-package :isa.cp1610)

(defmodel cp1610 :family cp1610 :isa cp1610
  :doc "General Instrument CP1610: 16-bit microprocessor with 10-bit instruction decles"
  :features (:sdbd :intrm :decle10)
  :width 16)
