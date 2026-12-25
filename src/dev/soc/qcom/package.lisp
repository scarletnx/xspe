;;;; package.lisp - the DEV.SOC.QCOM package: Qualcomm Snapdragon SM8975 (Hawi) SoC peripheral blocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.soc.qcom
  (:use :cl :core :lib :dev :dev.irq.gic :dev.io.serial :dev.io.gpio :dev.bus.pci :dev.storage.blk)
  (:export
    ;; GICv3.1 + ESPI (gicv3.lisp)
    #:+qcom-gic-cpus+ #:+qcom-gic-espi-base+ #:+qcom-gic-espi-max+
    #:qcom-gic #:make-qcom-gic #:qgic-core #:qgic-reset
    #:qgic-dist-read #:qgic-dist-write #:qgic-redist-read #:qgic-redist-write
    #:qgic-ppi #:qgic-spi #:qgic-espi #:qgic-irq #:qgic-fiq
    ;; QTimer (qtimer.lisp)
    #:+qcom-qtimer-hz+
    #:qcom-qtimer #:make-qcom-qtimer #:qt-reset #:qt-tick #:qt-count
    #:qt-ac-read #:qt-ac-write #:qt-frame-read #:qt-frame-write
    ;; RPMh RSC and PDC (rpmh.lisp)
    #:qcom-rpmh #:make-qcom-rpmh #:qrpmh-reset #:qrpmh-read #:qrpmh-write
    #:qcom-pdc #:make-qcom-pdc #:qpdc-reset #:qpdc-read #:qpdc-write #:qpdc-set-wakeup
    ;; TLMM GPIO pinmux (tlmm.lisp)
    #:+qcom-tlmm-pins+
    #:qcom-tlmm #:make-qcom-tlmm #:qtlmm-gpio #:qtlmm-reset #:qtlmm-read #:qtlmm-write
    #:qtlmm-pin-cfg #:qtlmm-set-input
    ;; QUPv3 / GENI SE (geni.lisp)
    #:+geni-proto-none+ #:+geni-proto-spi+ #:+geni-proto-uart+ #:+geni-proto-i2c+
    #:qcom-geni #:make-qcom-geni #:qgeni-link #:qgeni-reset #:qgeni-read #:qgeni-write
    #:qgeni-rx-push #:qgeni-tx-take
    ;; APPS / GPU SMMU (smmu.lisp)
    #:+qcom-smmu-cbs+ #:+qcom-smmu-smrs+
    #:qcom-smmu #:make-qcom-smmu #:qsmmu-reset #:qsmmu-read #:qsmmu-write
    #:qsmmu-cb-sctlr #:qsmmu-cb-ttbr0
    ;; Adreno KGSL / GMU (kgsl.lisp)
    #:+qcom-a850-chip-id+
    #:qcom-kgsl #:make-qcom-kgsl #:qkgsl-reset #:qkgsl-read #:qkgsl-write
    #:qgmu-read #:qgmu-write #:qkgsl-chip-id #:qkgsl-raise-irq
    ;; UFS Host Controller (ufs.lisp)
    #:qcom-ufs #:make-qcom-ufs #:qufs-blk #:qufs-reset #:qufs-read #:qufs-write
    #:qufs-attach #:qufs-uic-done-p
    ;; PCIe Root Complex (pcie.lisp)
    #:qcom-pcie #:make-qcom-pcie #:qpcie-cfg #:qpcie-irq #:qpcie-reset
    #:qpcie-parf-read #:qpcie-parf-write #:qpcie-dbi-read #:qpcie-dbi-write
    #:qpcie-link-up-p
    ;; IPCC / GLINK mailbox (ipcc.lisp)
    #:+ipcc-client-aop+ #:+ipcc-client-tz+ #:+ipcc-client-mpss+ #:+ipcc-client-lpass+
    #:+ipcc-client-spss+ #:+ipcc-client-apss+ #:+ipcc-client-cdsp+ #:+ipcc-client-wpss+
    #:qcom-ipcc #:make-qcom-ipcc #:qipcc-reset #:qipcc-read #:qipcc-write
    #:qipcc-signal #:qipcc-pending-p
    ;; Composed SM8975 SoC (soc.lisp)
    #:qcom-soc #:make-qcom-soc
    #:qsoc-gic #:qsoc-qtimer #:qsoc-rpmh #:qsoc-pdc #:qsoc-tlmm #:qsoc-geni0
    #:qsoc-smmu-apps #:qsoc-smmu-gpu #:qsoc-kgsl #:qsoc-ufs #:qsoc-pcie #:qsoc-ipcc
    #:qsoc-reset #:qsoc-tick #:qsoc-sync-irqs))
