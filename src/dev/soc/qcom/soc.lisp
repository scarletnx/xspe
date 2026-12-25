;;;; soc.lisp - Composed Qualcomm Snapdragon SM8975 (Hawi) SoC device container.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Aggregates all SM8975 peripheral blocks into a single QCOM-SOC struct (zero package
;;;; globals) so a machine under src/sys/arm/qcom/ wires the physical bus map and CPU
;;;; interrupts cleanly to one SoC instance.

(in-package :dev.soc.qcom)

(defstruct (qcom-soc (:include dev) (:conc-name qsoc-))
  (gic (make-qcom-gic) :type qcom-gic)
  (qtimer (make-qcom-qtimer) :type qcom-qtimer)
  (rpmh (make-qcom-rpmh) :type qcom-rpmh)
  (pdc (make-qcom-pdc) :type qcom-pdc)
  (tlmm (make-qcom-tlmm) :type qcom-tlmm)
  (geni0 (make-qcom-geni) :type qcom-geni)
  (smmu-apps (make-qcom-smmu) :type qcom-smmu)
  (smmu-gpu (make-qcom-smmu) :type qcom-smmu)
  (kgsl (make-qcom-kgsl) :type qcom-kgsl)
  (ufs (make-qcom-ufs) :type qcom-ufs)
  (pcie (make-qcom-pcie) :type qcom-pcie)
  (ipcc (make-qcom-ipcc) :type qcom-ipcc))

(defun qsoc-reset (s)
  (declare (type qcom-soc s))
  (dev-reset s)
  (qgic-reset (qsoc-gic s))
  (qt-reset (qsoc-qtimer s))
  (qrpmh-reset (qsoc-rpmh s))
  (qpdc-reset (qsoc-pdc s))
  (qtlmm-reset (qsoc-tlmm s))
  (qgeni-reset (qsoc-geni0 s))
  (qsmmu-reset (qsoc-smmu-apps s))
  (qsmmu-reset (qsoc-smmu-gpu s))
  (qkgsl-reset (qsoc-kgsl s))
  (qufs-reset (qsoc-ufs s))
  (qpcie-reset (qsoc-pcie s))
  (qipcc-reset (qsoc-ipcc s))
  nil)

(defun qsoc-tick (s qtimer-ticks)
  "Advance the 19.2 MHz QTimer by QTIMER-TICKS."
  (declare (type qcom-soc s) (type u64 qtimer-ticks))
  (qt-tick (qsoc-qtimer s) qtimer-ticks)
  nil)

(defun qsoc-sync-irqs (s tlmm-spi geni-spi kgsl-spi ufs-espi rpmh-spi ipcc-spi pcie-spi)
  "Route peripheral IRQ outputs onto the SM8975 GICv3.1 SPI/ESPI lines."
  (declare (type qcom-soc s)
           (type u32 tlmm-spi geni-spi kgsl-spi ufs-espi rpmh-spi ipcc-spi pcie-spi))
  (let ((g (qsoc-gic s)))
    (declare (type qcom-gic g))
    (qgic-spi g tlmm-spi (if (/= (dev-irq (qsoc-tlmm s)) 0) 1 0))
    (qgic-spi g geni-spi (if (/= (dev-irq (qsoc-geni0 s)) 0) 1 0))
    (qgic-spi g kgsl-spi (if (/= (dev-irq (qsoc-kgsl s)) 0) 1 0))
    (qgic-spi g rpmh-spi (if (/= (dev-irq (qsoc-rpmh s)) 0) 1 0))
    (qgic-spi g ipcc-spi (if (/= (dev-irq (qsoc-ipcc s)) 0) 1 0))
    (qgic-spi g pcie-spi (if (/= (dev-irq (qsoc-pcie s)) 0) 1 0))
    ;; SM8975/Hawi routes UFS onto GICv3.1 Extended SPIs (GIC_ESPI)
    (qgic-espi g ufs-espi (if (/= (dev-irq (qsoc-ufs s)) 0) 1 0))
    ;; QTimer frame 0 physical/virtual interrupts onto GIC PPIs 30/27 (CPU 0)
    (let ((qt-irq (dev-irq (qsoc-qtimer s))))
      (declare (type u32 qt-irq))
      (when (logbitp 0 qt-irq) (qgic-ppi g 0 30 1))
      (when (logbitp 1 qt-irq) (qgic-ppi g 0 27 1)))
    (setf (dev-irq s) (qgic-irq g 0)))
  nil)
