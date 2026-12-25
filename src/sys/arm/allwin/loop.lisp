;;;; loop.lisp - Allwinner A10/H3/R40 reset, stepping, timer tick, and slice runner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.allwin)

(defconstant +slice-insns+ 400000)

(defun allwin-reset ()
  (gic-reset *gic*)
  (uart-reset *uart0*)
  (sdhci-attach *sdhci*)
  (sdhci-reset *sdhci* 1)
  (dev-reset *ccu*)
  (dev-reset *emac*)
  (dotimes (i 3)
    (setf (aref *pic-pend* i) 0 (aref *pic-en* i) 0 (aref *pic-mask* i) 0))
  (setq *insns* 0 *frames* 0 *cycles* 0 *stop* 0
        *tmr-ien* 0 *tmr-sta* 0 *tmr-ctrl* 0 *tmr-intv* 0 *tmr-cur* 0)
  (dotimes (i 32) (setf (aref (arm-cp15 *cpu*) i) 0))
  (setf (aref (arm-cp15 *cpu*) +cp15-control+) #x00C50078
        (arm-vbase *cpu*) 0
        (arm-halted *cpu*) 0
        (arm-irq-line *cpu*) 0
        (arm-fiq-line *cpu*) 0)
  (arm-reset *cpu*)
  (setf (arm-pc *cpu*) *entry*
        (arm-npc *cpu*) *entry*
        (arm-exc *cpu*) 0)
  nil)

(defun allwin-step ()
  (arm-step *cpu*)
  (setq *insns* (+ *insns* 1)
        *cycles* (+ *cycles* 1))
  (unless (= (arm-exc *cpu*) 0)
    (when (= (arm-take-exception *cpu*) 0)
      (say 0 "allwin: unpredictable instruction at " (hex (arm-pc *cpu*) 8))
      (setq *stop* 2)))
  nil)

(defun allwin-run-slice (max-insns)
  (declare (type u64 max-insns))
  (let ((budget +slice-insns+))
    (declare (type u32 budget))
    (when (and (> max-insns 0) (< max-insns budget))
      (setq budget (wrap 32 max-insns)))
    (dotimes (i budget)
      (when (/= *stop* 0) (return))
      (allwin-step)
      (when (= (logand i #x3FF) #x3FF)
        (allwin-timer-tick 1024)
        (allwin-sync-irqs)))
    (setq *frames* (+ *frames* 1)))
  nil)
