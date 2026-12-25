;;;; loop.lisp - Xilinx Zynq/ZynqMP/Versal reset, A32/A64 stepping, TTC tick, and slice runner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.xilinx)

(defconstant +slice-insns+ 400000)

(defun xilinx-pc ()
  (with-machine-model (xilinx)
    (feature-case
      (:a64 (isa.a64:a64-pc *cpu64*))
      (t (isa.a32:arm-pc *cpu32*)))))

(defun xilinx-reset ()
  (gic-reset *gic*)
  (pl011-reset *pl011-0*)
  (pl011-reset *pl011-1*)
  (sdhci-attach *sdhci*)
  (sdhci-reset *sdhci* 1)
  (dev-reset *cuart0*)
  (dev-reset *cuart1*)
  (dev-reset *slcr*)
  (setq *insns* 0 *frames* 0 *cycles* 0 *stop* 0 *slcr-locked* 1
        *ttc-clk* 0 *ttc-ctrl* 1 *ttc-cnt* 0 *ttc-intv* #xFFFF *ttc-isr* 0 *ttc-ier* 0)
  (with-machine-model (xilinx)
    (feature-case
      (:a64
       (setf (isa.a64:a64-mpidr *cpu64*) #x80000000
             (isa.a64:a64-rvbar *cpu64*) *entry*
             (isa.a64:a64-irq *cpu64*) 0
             (isa.a64:a64-fiq *cpu64*) 0)
       (isa.a64:a64-reset *cpu64*))
      (t
       (dotimes (i 32) (setf (aref (isa.a32:arm-cp15 *cpu32*) i) 0))
       (setf (aref (isa.a32:arm-cp15 *cpu32*) isa.a32:+cp15-control+) #x00C50078
             (isa.a32:arm-vbase *cpu32*) 0
             (isa.a32:arm-halted *cpu32*) 0
             (isa.a32:arm-irq-line *cpu32*) 0
             (isa.a32:arm-fiq-line *cpu32*) 0)
       (isa.a32:arm-reset *cpu32*)
       (setf (isa.a32:arm-pc *cpu32*) (wrap 32 *entry*)
             (isa.a32:arm-npc *cpu32*) (wrap 32 *entry*)
             (isa.a32:arm-exc *cpu32*) 0))))
  nil)

(defun xilinx-step ()
  (with-machine-model (xilinx)
    (feature-case
      (:a64
       (isa.a64:a64-step *cpu64*)
       (when (/= (isa.a64:a64-exc *cpu64*) 0)
         (say 0 "xilinx: A64 refusal " (udec (isa.a64:a64-refused *cpu64*))
              " at " (hex (isa.a64:a64-pc *cpu64*) 16))
         (setq *stop* 2)))
      (t
       (isa.a32:arm-step *cpu32*)
       (unless (= (isa.a32:arm-exc *cpu32*) 0)
         (when (= (isa.a32:arm-take-exception *cpu32*) 0)
           (say 0 "xilinx: unpredictable instruction at " (hex (isa.a32:arm-pc *cpu32*) 8))
           (setq *stop* 2))))))
  (setq *insns* (+ *insns* 1)
        *cycles* (+ *cycles* 1))
  nil)

(defun xilinx-run-slice (max-insns)
  (declare (type u64 max-insns))
  (let ((budget +slice-insns+))
    (declare (type u32 budget))
    (when (and (> max-insns 0) (< max-insns budget))
      (setq budget (wrap 32 max-insns)))
    (dotimes (i budget)
      (when (/= *stop* 0) (return))
      (xilinx-step)
      (when (= (logand i #x3FF) #x3FF)
        (xilinx-ttc-tick 1024)
        (xilinx-sync-irqs)))
    (setq *frames* (+ *frames* 1)))
  nil)
