;;;; leon3.lisp - Aeroflex Gaisler LEON3 generic SPARC v8 SoC model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Aeroflex Gaisler LEON3 / GRLIB ([GRLIB]): RAM at 0x40000000, AMBA Plug&Play
;;;; at 0xFFFFF000, APBUART at 0x80000100, IRQMP at 0x80000200, GPTIMER at 0x80000300.
;;;; QEMU leon3_generic defaults *(unverified)* from [QEMU].

(in-package :sys.sun4m)

(defmodel leon3 :family sun4m :role :machine
  :doc "Aeroflex Gaisler LEON3 (leon3_generic): GRLIB AMBA PnP, APBUART, IRQMP, GPTIMER"
  :features (:leon3 :grlib :apbuart :irqmp :gptimer)
  :machine-id #x00
  :dram-mib 64
  :cpu-hz 40000000
  :fb-width 640
  :fb-height 480
  :iommu-base 0
  :slavio-base 0
  :escc-base 0
  :esp-base 0
  :fb-base 0
  :prom-base #x00000000
  :reset-pc #x40000000)
