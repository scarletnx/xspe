;;;; bus.lisp - a machine's memory map under Nios II loads, stores and fetches (XSPE_NIOS2_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after state.lisp when a machine sets XSPE_NIOS2_BUS
;;;; (src/isa/nios2/files.cmake). Routes physical reads, writes and fetches
;;;; through nios2-bus-read{8,16,32} / nios2-bus-write{8,16,32}.

(in-package :isa.nios2)

(defbus nios2-bus nios2 :order :le :addr-width 32 :sizes (8 16 32))
