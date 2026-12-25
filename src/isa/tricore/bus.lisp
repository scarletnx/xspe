;;;; bus.lisp - a machine's memory map under TriCore loads, stores and fetches (XSPE_TRICORE_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after state.lisp when a machine sets XSPE_TRICORE_BUS
;;;; (src/isa/tricore/files.cmake). Routes physical reads, writes and fetches
;;;; through tc-bus-read{8,16,32,64} / tc-bus-write{8,16,32,64}.

(in-package :isa.tricore)

(defbus tc-bus tricore :order :le :addr-width 32 :sizes (8 16 32 64))
