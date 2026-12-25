;;;; loop.lisp - PowerPC Embedded / PReP execution step and slice loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ppcemb)

(defun ppcemb-step ()
  (when (/= (emb-irq-pending-p) 0)
    (ppc-interrupt *cpu* #x500))
  (ppu-step *cpu*)
  (setq *ticks* (+ *ticks* 1) *insns* (+ *insns* 1))
  (when (/= (ppu-exc *cpu*) 0)
    (ppc-take-exception *cpu*))
  nil)

(defun ppcemb-run-slice (budget)
  (declare (type u32 budget))
  (dotimes (i budget)
    (when (/= *stop-why* +stop-none+) (return))
    (ppcemb-step)
    (when (= (logand i #x3FF) #x3FF)
      (emb-tick 1024)))
  (setq *slices* (+ *slices* 1))
  *stop-why*)
