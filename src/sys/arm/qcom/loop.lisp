;;;; loop.lisp - Qualcomm Snapdragon SM8975 reset, boot, stepping, and slice runner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.qcom)

(defconstant +slice-insns+ 400000)

(defun qcom-reset ()
  (qsoc-reset *soc*)
  (setf (qkgsl-chip-id (qsoc-kgsl *soc*)) (qcom-gpu-chip-id))
  (setq *insns* 0 *cycles* 0 *slices* 0 *stop* +stop-none+ *exit-status* 0)
  (setf (a64-mpidr *cpu*) #x80020000        ; Prime cluster (Aff2=2, Aff1=0, Aff0=0)
        (a64-rvbar *cpu*) *entry*
        (a64-irq *cpu*) 0
        (a64-fiq *cpu*) 0
        (a64-serror *cpu*) 0)
  (a64-reset *cpu*)
  (setf (aref (a64-sr *cpu*) isa.a64::+sr-cntfrq-el0+) (qcom-qtimer-hz))
  nil)

(defun qcom-boot ()
  "Reset the SM8975 SoC and enter either bare-metal EL3h or Non-Secure EL1h for Linux Image."
  (qcom-reset)
  (when (= *start-el* 1)
    ;; Enter Non-Secure EL1h with X0 = DTB physical address (Linux ARM64 boot protocol)
    (setf (aref (a64-sr *cpu*) isa.a64::+sr-scr-el3+) #x501     ; RW=1 (AArch64), HCE=1, NS=1
          (aref (a64-sr *cpu*) isa.a64::+sr-hcr-el2+) (ash 1 31))
    (isa.a64::a64-set-pstate *cpu* #x3C5)                       ; EL1h, D A I F masked
    (setf (a64-pc *cpu*) *entry*
          (a64-npc *cpu*) *entry*
          (aref (a64-x *cpu*) 0) *dtb-addr*
          (aref (a64-x *cpu*) 1) 0
          (aref (a64-x *cpu*) 2) 0
          (aref (a64-x *cpu*) 3) 0))
  (qcom-sync-irqs)
  nil)

(defun qcom-step ()
  (a64-step *cpu*)
  (setq *insns* (+ *insns* 1)
        *cycles* (+ *cycles* 1))
  (when (/= (a64-exc *cpu*) 0)
    (say 0 "qcom: A64 refusal " (udec (a64-refused *cpu*))
         " at " (hex (a64-pc *cpu*) 16))
    (setq *stop* +stop-fault+))
  nil)

(defun qcom-run-slice (max-insns)
  (declare (type u64 max-insns))
  (let ((budget +slice-insns+))
    (declare (type u32 budget))
    (when (and (> max-insns 0) (< max-insns budget))
      (setq budget (wrap 32 max-insns)))
    (dotimes (i budget)
      (when (/= *stop* +stop-none+) (return))
      (qcom-step)
      (when (= (logand i #x3FF) #x3FF)
        (qsoc-tick *soc* 64)
        (qcom-sync-irqs)))
    (qcom-drain-uart)
    (qcom-sync-irqs)
    (setq *slices* (+ *slices* 1)))
  *stop*)
