;;;; loop.lisp - PowerPC Mac instruction step and frame execution loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ppcmac)

(defconstant +frame-insns+ 100000)

(defun ppcmac-step ()
  (when (/= (macio-irq-pending-p) 0)
    (ppc-interrupt *cpu* #x500))
  (ppu-step *cpu*)
  (setq *ticks* (+ *ticks* 1) *insns* (+ *insns* 1))
  (when (/= (ppu-exc *cpu*) 0)
    (ppc-take-exception *cpu*))
  nil)

(defun ppcmac-run-frame ()
  "Execute one frame slice of PowerPC Mac instructions and advance MacIO timers."
  (dotimes (i +frame-insns+)
    (when (/= *stop-why* +stop-none+) (return))
    (ppcmac-step)
    (when (= (logand i #x3FF) #x3FF)
      (macio-tick 1024)))
  (setq *frames* (+ *frames* 1))
  *stop-why*)
