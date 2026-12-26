;;;; bus.lisp - a machine's memory map under Axis CRIS loads, stores and fetches (XSPE_CRIS_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after state.lisp when a machine sets XSPE_CRIS_BUS
;;;; (src/isa/cris/files.cmake). Routes physical reads, writes and fetches
;;;; through cris-bus-read{8,16,32} / cris-bus-write{8,16,32}.

(in-package :isa.cris)

(defbus cris-bus cris :order :le :addr-width 32 :sizes (8 16 32))
