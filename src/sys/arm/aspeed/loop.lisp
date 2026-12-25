;;;; loop.lisp - ASPEED & NPCM750 BMC reset, stepping, timer/SysTick, and slice runner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.aspeed)

(defconstant +slice-insns+ 400000)

(defun aspeed-reset ()
  (gic-reset *gic*)
  (nvic-reset *nvic*)
  (uart-reset *uart*)
  (pflash-reset *flash*)
  (dev-reset *scu*)
  (dev-reset *i2c-dev*)
  (dev-reset *fmc*)
  (setq *insns* 0 *frames* 0 *cycles* 0 *stop* 0 *scu-unlock* 1
        *vic-raw-l* 0 *vic-raw-h* 0 *vic-en-l* 0 *vic-en-h* 0 *vic-sel-l* 0 *vic-sel-h* 0
        *tmr-ctrl* 0 *tmr-status* 0 *tmr-reload* 0 *tmr-cur* 0)
  (dotimes (i 32) (setf (aref (arm-cp15 *cpu*) i) 0))
  (setf (aref (arm-cp15 *cpu*) +cp15-control+) #x00C50078
        (arm-vbase *cpu*) 0
        (arm-halted *cpu*) 0
        (arm-irq-line *cpu*) 0
        (arm-fiq-line *cpu*) 0)
  (arm-reset *cpu*)
  (with-machine-model (aspeed)
    (feature-case
      (:cortex-m
       (let ((pc (logand *entry* #xFFFFFFFE))
             (thumb (if (logbitp 0 *entry*) #x20 0)))
         (declare (type u32 pc thumb))
         (setf (aref (arm-r *cpu*) 13) *init-sp*
               (arm-cpsr *cpu*) (logior (logand (arm-cpsr *cpu*) #xFFFFFFDF) thumb)
               (arm-pc *cpu*) pc
               (arm-npc *cpu*) pc)))
      (t
       (setf (arm-pc *cpu*) *entry*
             (arm-npc *cpu*) *entry*))))
  (setf (arm-exc *cpu*) 0)
  nil)

(defun aspeed-step ()
  (arm-step *cpu*)
  (setq *insns* (+ *insns* 1)
        *cycles* (+ *cycles* 1))
  (unless (= (arm-exc *cpu*) 0)
    (when (= (arm-take-exception *cpu*) 0)
      (say 0 "aspeed: unpredictable instruction at " (hex (arm-pc *cpu*) 8))
      (setq *stop* 2)))
  nil)

(defun aspeed-run-slice (max-insns)
  (declare (type u64 max-insns))
  (let ((budget +slice-insns+))
    (declare (type u32 budget))
    (when (and (> max-insns 0) (< max-insns budget))
      (setq budget (wrap 32 max-insns)))
    (dotimes (i budget)
      (when (/= *stop* 0) (return))
      (aspeed-step)
      (when (= (logand i #x3FF) #x3FF)
        (aspeed-timer-tick 1024)
        (with-machine-model (aspeed)
          (when (model-has :nvic)
            (nvic-systick-tick *nvic* 1024)))
        (aspeed-sync-irqs)))
    (setq *frames* (+ *frames* 1)))
  nil)
