;;;; bus.lisp - a machine's memory map under S+core loads, stores and fetches (XSPE_SCORE_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(defbus score-bus score :order :le :addr-width 32 :sizes (8 16 32))
