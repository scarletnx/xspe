;;;; loop.lisp - PowerPC pSeries / PowerNV instruction step and slice loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pseries)

(defconstant +exc-hcall-code+ 10)
(defconstant +exc-undescribed-code+ 13)

(defun pseries-check-irqs ()
  "Deliver pending external (#x500) or decrementer (#x900) interrupt when MSR[EE]=1."
  (let ((ext (with-machine-model (pseries)
               (if (model-has :powernv)
                   (if (or (/= (opal-lpc-irq-p) 0) (/= (spapr-irq-pending-p) 0)) 1 0)
                   (spapr-irq-pending-p)))))
    (declare (type u32 ext))
    (when (/= ext 0)
      (ppc-interrupt *cpu* #x500)))
  (when (/= (ppc64-dec-pending *cpu*) 0)
    (ppc-interrupt *cpu* #x900))
  nil)

(defun pseries-step ()
  "Execute one PowerPC64 instruction, dispatching sPAPR hypercalls and Book III exceptions."
  (pseries-check-irqs)
  (ppu-step *cpu*)
  (setq *ticks* (+ *ticks* 1) *insns* (+ *insns* 1))
  (let ((exc (ppu-exc *cpu*)))
    (declare (type u8 exc))
    (cond
      ((= exc 0) nil)
      ;; sPAPR hypercall (sc 1): handled directly by hypervisor when :spapr feature is active
      ((and (= exc +exc-hcall-code+)
            (with-machine-model (pseries) (model-has :spapr)))
       (setf (ppu-exc *cpu*) 0
             (ppu-pc *cpu*) (wrap 64 (+ (ppu-pc *cpu*) 4))
             (ppu-npc *cpu*) (ppu-pc *cpu*))
       (spapr-hcall *cpu*))
      ((= exc +exc-undescribed-code+)
       (say 0 "pseries: undescribed exception at pc " (hex (ppu-pc *cpu*) 16))
       (setq *stop-why* +stop-fault+))
      (t (ppc-take-exception *cpu*))))
  nil)

(defun pseries-run-slice (budget)
  "Run up to BUDGET instructions or until halt/reboot/fault."
  (declare (type u32 budget))
  (dotimes (i budget)
    (when (/= *stop-why* +stop-none+) (return))
    (pseries-step))
  (setq *slices* (+ *slices* 1))
  *stop-why*)
