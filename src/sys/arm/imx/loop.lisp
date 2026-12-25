;;;; loop.lisp - NXP i.MX reset, stepping, EPIT/GPT tick, and slice runner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.imx)

(defconstant +slice-insns+ 400000)

(defun imx-reset ()
  (gic-reset *gic*)
  (sdhci-attach *sdhci*)
  (sdhci-reset *sdhci* 1)
  (dev-reset *uart1*)
  (dev-reset *uart2*)
  (dev-reset *ccm*)
  (dev-reset *src*)
  (setq *insns* 0 *frames* 0 *cycles* 0 *stop* 0
        *epit-cr* 0 *epit-sr* 0 *epit-lr* #xFFFFFFFF *epit-cmpr* 0 *epit-cnr* #xFFFFFFFF
        *gpt-cr* 0 *gpt-pr* 0 *gpt-sr* 0 *gpt-ir* 0 *gpt-ocr1* #xFFFFFFFF *gpt-cnt* 0
        *avic-enh* 0 *avic-enl* 0 *avic-pendh* 0 *avic-pendl* 0 *avic-typeh* 0 *avic-typel* 0)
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

(defun imx-step ()
  (arm-step *cpu*)
  (setq *insns* (+ *insns* 1)
        *cycles* (+ *cycles* 1))
  (unless (= (arm-exc *cpu*) 0)
    (when (= (arm-take-exception *cpu*) 0)
      (say 0 "imx: unpredictable instruction at " (hex (arm-pc *cpu*) 8))
      (setq *stop* 2)))
  nil)

(defun imx-run-slice (max-insns)
  (declare (type u64 max-insns))
  (let ((budget +slice-insns+))
    (declare (type u32 budget))
    (when (and (> max-insns 0) (< max-insns budget))
      (setq budget (wrap 32 max-insns)))
    (dotimes (i budget)
      (when (/= *stop* 0) (return))
      (imx-step)
      (when (= (logand i #x3FF) #x3FF)
        (imx-timers-tick 1024)
        (imx-sync-irqs)))
    (setq *frames* (+ *frames* 1)))
  nil)
