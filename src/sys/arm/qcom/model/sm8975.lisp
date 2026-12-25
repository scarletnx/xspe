;;;; sm8975.lisp - Qualcomm SM8975 (Hawi / Snapdragon 8 Elite Extreme Gen 6) machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts researched from upstream Linux hawi.dtsi and Motorola Mobility's
;;;; Android 17 kernel source release MMI-A172CW.36-19-4 for Motorola Signature 27 ("wukong")
;;;; [MOTMSM-SM8975] (GPL-2.0-only, facts only; written cleanly from scratch):
;;;;
;;;;   Verified platform facts:
;;;;     - SoC / codename: SM8975 ("hawi"), Snapdragon 8 Elite Extreme Gen 6 (2nm TSMC N2P)
;;;;     - CPU: 8-core Qualcomm Oryon PartNum 3 (2+3+3 clusters: 3x qcom,oryon-3-2 MIDR 0x512F0031,
;;;;       3x qcom,oryon-3-1 MIDR 0x511F0031, 2x qcom,oryon-3-0 MIDR 0x510F0031 up to ~5.0 GHz),
;;;;       16 MiB shared Oryon Flex L2 cache (isa.a64 model: oryon3)
;;;;     - GPU: Adreno 850 (a8xx gen 2, 3 slices, 18 MiB GMEM, Matrix ALU / MALU; chip_id 0x44051431
;;;;       for Adreno 850v2; isa.adreno model: a850)
;;;;     - GICv3.1 with Extended SPI (ESPI): GICD at 0x17000000, GICR at 0x17080000
;;;;     - QTimer / ARM Arch Timer: 0x17810000, 19.2 MHz (CNTFRQ_EL0 = 19200000)
;;;;
;;;;   Snapdragon 8-series architectural defaults marked *(unverified)* until checked directly
;;;;   against the MMI-A172CW.36-19-4 hawi.dtsi binary/source:
;;;;     - DRAM base 0x80000000, QTMR_V1 frame 0 at 0x17820000
;;;;     - TLMM pinctrl 0x0F100000 (SPI 208), UFSHC 0x01D84000 (GIC_ESPI 0)
;;;;     - Adreno KGSL 3D0 0x03D00000 (SPI 300), GMU 0x03D6A000, GPU-SMMU 0x03DA0000
;;;;     - APPS-SMMU 0x15000000, RPMh RSC 0x179C0000 (SPI 3), PDC 0x0B220000
;;;;     - QUPv3 GENI UART0 0x00A80000 (SPI 353), PCIe0 PARF 0x01C00000 / DBI 0x01C08000 (SPI 141)
;;;;     - IPCC MPROC 0x00408000 (SPI 229)

(in-package :sys.arm.qcom)

(defmodel sm8975 :family qcom :role :machine
  :doc "Qualcomm SM8975 (Hawi / Snapdragon 8 Elite Extreme Gen 6): Oryon 3x8, Adreno 850, GICv3.1+ESPI, QTimer, TLMM, GENI, SMMU, UFS, PCIe, IPCC"
  :features (:gicv3 :espi :qtimer :rpmh :pdc :tlmm :geni :smmu :kgsl :ufs :pcie :ipcc :fdt)
  :soc-name "SM8975"
  :codename "hawi"
  :cpu-model oryon3
  :gpu-model a850
  :gpu-chip-id #x44051431
  :gpu-gmem-bytes 18874368
  :cores 8
  :cpu-hz 5000000000
  ;; Physical memory map (MMIO below 0x20000000; DDR starts at 0x80000000 *(unverified)*)
  :ram-base #x80000000
  :ram-default-mib 256
  :load-offset #x00080000
  :gicd-base #x17000000
  :gicr-base #x17080000
  :qtimer-base #x17810000
  :qtimer-v1-base #x17820000
  :qtimer-hz 19200000
  :rpmh-base #x179C0000
  :pdc-base #x0B220000
  :tlmm-base #x0F100000
  :geni0-base #x00A80000
  :smmu-apps-base #x15000000
  :smmu-gpu-base #x03DA0000
  :kgsl-base #x03D00000
  :gmu-base #x03D6A000
  :ufs-base #x01D84000
  :pcie-parf-base #x01C00000
  :pcie-dbi-base #x01C08000
  :ipcc-base #x00408000
  ;; Interrupt routing *(unverified exact SM8975 SPI/ESPI indices)*
  :tlmm-spi 208
  :geni0-spi 353
  :kgsl-spi 300
  :ufs-espi 0
  :rpmh-spi 3
  :ipcc-spi 229
  :pcie-spi 141)
