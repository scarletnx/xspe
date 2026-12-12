;;;; score3.lisp - Sunplus S+core 3 (32-bit RISC+DSP, 16/32/48-bit) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.score)

(defmodel score3
  :isa (score32 score16 score48)
  :features (:score3)
  :doc "Sunplus S+core 3: 32-bit RISC+DSP with 16-bit, 32-bit and 48-bit instructions")
