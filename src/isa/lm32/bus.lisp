;;;; bus.lisp - a machine's memory map under LatticeMico32 loads, stores and fetches (XSPE_LM32_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after state.lisp when a machine sets XSPE_LM32_BUS
;;;; (src/isa/lm32/files.cmake). Routes physical reads, writes and fetches
;;;; through lm32-bus-read{8,16,32} / lm32-bus-write{8,16,32}.

(in-package :isa.lm32)

(defbus lm32-bus lm32 :order :be :addr-width 32 :sizes (8 16 32))
