;;;; loop.lisp - ARM Versatile / RealView / Integrator/CP reset, stepping, and frame runner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.versatil)

(defconstant +slice-insns+ 400000)

(defun versatil-reset ()
  "Reset CPU and all on-board peripherals for the active board revision."
  (with-machine-model (versatil)
    (pl190-reset *vic*)
    (gic-reset *gic*)
    (pl011-reset *uart0*)
    (pl011-reset *uart1*)
    (pl011-reset *uart2*)
    (sp804-reset *tmr0*)
    (sp804-reset *tmr1*)
    (pl031-reset *rtc*)
    (pl110-reset *pl110*)
    (pl110-set-variant *pl110* (model-value :clcd-variant))
    (pl061-reset *gpio*)
    (pci-cfg-init *pci-host* #x10EE #x0300 0 #x060000 #x0007)
    (dev-reset *sysregs*)
    (dev-reset *sic*)
    (dev-reset *smc*)
    (setq *insns* 0 *frames* 0 *cycles* 0 *stop* 0 *rtc-sub* 0 *sys-flags* 0 *sys-lock* 0)
    (dotimes (i 32) (setf (aref (arm-cp15 *cpu*) i) 0))
    (setf (aref (arm-cp15 *cpu*) +cp15-control+) #x00C50078
          (arm-vbase *cpu*) 0
          (arm-halted *cpu*) 0
          (arm-irq-line *cpu*) 0
          (arm-fiq-line *cpu*) 0)
    (arm-reset *cpu*)
    (setf (arm-pc *cpu*) *entry*
          (arm-npc *cpu*) *entry*
          (arm-exc *cpu*) 0))
  nil)

(defun versatil-step ()
  "Execute one AArch32 instruction and handle exceptions."
  (arm-step *cpu*)
  (setq *insns* (+ *insns* 1)
        *cycles* (+ *cycles* 1))
  (unless (= (arm-exc *cpu*) 0)
    (when (= (arm-take-exception *cpu*) 0)
      (say 0 "versatil: unpredictable instruction at " (hex (arm-pc *cpu*) 8))
      (setq *stop* 2)))
  nil)

(defun versatil-run-frame (max-insns)
  "Advance one 60 Hz frame slice (at most MAX-INSNS instructions if non-zero)."
  (declare (type u64 max-insns))
  (let ((budget +slice-insns+))
    (declare (type u32 budget))
    (when (and (> max-insns 0) (< max-insns budget))
      (setq budget (wrap 32 max-insns)))
    (dotimes (i budget)
      (when (/= *stop* 0) (return))
      (versatil-step)
      (when (= (logand i #x3FF) #x3FF)
        (sp804-tick *tmr0* 1024)
        (sp804-tick *tmr1* 1024)
        (versatil-sync-irqs)))
    (setq *rtc-sub* (+ *rtc-sub* 1))
    (when (>= *rtc-sub* 60)
      (setq *rtc-sub* 0)
      (pl031-tick *rtc* 1))
    (pl110-vblank *pl110*)
    (versatil-sync-irqs)
    (setq *frames* (+ *frames* 1)))
  nil)
