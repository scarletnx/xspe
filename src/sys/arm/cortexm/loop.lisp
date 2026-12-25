;;;; loop.lisp - ARM Cortex-M reset, Thumb-2 stepping, NVIC/SysTick tick, and slice runner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.cortexm)

(defconstant +slice-insns+ 200000)

(defun cortexm-reset ()
  (nvic-reset *nvic*)
  (pl011-reset *pl011*)
  (sp804-reset *tmr*)
  (pl031-reset *rtc*)
  (pl061-reset *gpio*)
  (dev-reset *uart-dev*)
  (dev-reset *rcc*)
  (setq *insns* 0 *frames* 0 *cycles* 0 *stop* 0 *uart-ctrl* 0 *uart-int* 0 *uart-baud* 0)
  (dotimes (i 32) (setf (aref (arm-cp15 *cpu*) i) 0))
  (setf (arm-vbase *cpu*) 0
        (arm-halted *cpu*) 0
        (arm-irq-line *cpu*) 0
        (arm-fiq-line *cpu*) 0)
  (arm-reset *cpu*)
  ;; Cortex-M starts in Thumb state with MSP from vector 0 and PC from vector 1 (LSB cleared)
  (let ((pc (logand *entry* #xFFFFFFFE))
        (thumb (if (logbitp 0 *entry*) #x20 0)))
    (declare (type u32 pc thumb))
    (setf (aref (arm-r *cpu*) 13) *init-sp*
          (arm-cpsr *cpu*) (logior (logand (arm-cpsr *cpu*) #xFFFFFFDF) thumb)
          (arm-pc *cpu*) pc
          (arm-npc *cpu*) pc
          (arm-exc *cpu*) 0))
  nil)

(defun cortexm-step ()
  (arm-step *cpu*)
  (setq *insns* (+ *insns* 1)
        *cycles* (+ *cycles* 1))
  (unless (= (arm-exc *cpu*) 0)
    (when (= (arm-take-exception *cpu*) 0)
      (say 0 "cortexm: unpredictable instruction at " (hex (arm-pc *cpu*) 8))
      (setq *stop* 2)))
  nil)

(defun cortexm-run-slice (max-insns)
  (declare (type u64 max-insns))
  (let ((budget +slice-insns+))
    (declare (type u32 budget))
    (when (and (> max-insns 0) (< max-insns budget))
      (setq budget (wrap 32 max-insns)))
    (dotimes (i budget)
      (when (/= *stop* 0) (return))
      (cortexm-step)
      (when (= (logand i #xFF) #xFF)
        (nvic-systick-tick *nvic* 256)
        (sp804-tick *tmr* 256)
        (with-machine-model (cortexm)
          (nvic-set-irq *nvic* (model-value :timer-irq) (sp804-combined-irq *tmr*)))
        (setf (arm-irq-line *cpu*) (if (/= (dev-irq *nvic*) 0) 1 0))))
    (setq *frames* (+ *frames* 1)))
  nil)
