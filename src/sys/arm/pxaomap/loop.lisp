;;;; loop.lisp - PXA/OMAP/SA-1110/MV88W8618 reset, stepping, timer tick, and slice runner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.pxaomap)

(defconstant +slice-insns+ 400000)

(defun pxaomap-reset ()
  (uart-reset *uart*)
  (gpio-reset *gpio*)
  (pflash-reset *flash*)
  (dev-reset *sa-uart*)
  (dotimes (i 3)
    (setf (aref *ic-raw* i) 0
          (aref *ic-mask* i) (with-machine-model (pxaomap)
                               (feature-case ((:omap1 :omap2) #xFFFFFFFF) (t 0)))
          (aref *ic-fiq* i) 0))
  (dotimes (i 4) (setf (aref *osmr* i) 0))
  (setq *insns* 0 *frames* 0 *cycles* 0 *stop* 0 *oscr* 0 *ossr* 0 *oier* 0 *ower* 0)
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

(defun pxaomap-step ()
  (arm-step *cpu*)
  (setq *insns* (+ *insns* 1)
        *cycles* (+ *cycles* 1))
  (unless (= (arm-exc *cpu*) 0)
    (when (= (arm-take-exception *cpu*) 0)
      (say 0 "pxaomap: unpredictable instruction at " (hex (arm-pc *cpu*) 8))
      (setq *stop* 2)))
  nil)

(defun pxaomap-run-slice (max-insns)
  (declare (type u64 max-insns))
  (let ((budget +slice-insns+))
    (declare (type u32 budget))
    (when (and (> max-insns 0) (< max-insns budget))
      (setq budget (wrap 32 max-insns)))
    (dotimes (i budget)
      (when (/= *stop* 0) (return))
      (pxaomap-step)
      (when (= (logand i #x3FF) #x3FF)
        (pxaomap-timer-tick 1024)
        (pxaomap-sync-irqs)))
    (setq *frames* (+ *frames* 1)))
  nil)
