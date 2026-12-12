;;;; score7.lisp - Sunplus S+core 7 (32-bit RISC+DSP, 16/32-bit + PCE parallel) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(defmodel score7
  :isa (score32 score16 score48)
  :features (:score7)
  :default t
  :doc "Sunplus S+core 7: 32-bit RISC+DSP with 16-bit compressed and 16+16 PCE parallel execution")
