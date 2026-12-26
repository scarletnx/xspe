<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/soc/qcom` — Qualcomm Snapdragon SoC Device Collection

Reusable Qualcomm Snapdragon SoC peripheral blocks (`:dev.soc.qcom`) modelling the
hardware subsystems of the **SM8975** ("hawi", Snapdragon 8 Elite Extreme Gen 6) and
compatible modern Snapdragon mobile SoCs.

## Hardware sources and licence boundary

Hardware facts (base addresses, IRQ topology, GICv3.1/ESPI layout, QTimer frequency,
Adreno 850 chip-id, Oryon 3 clusters) are gathered from public upstream Linux device-tree
bindings (`arch/arm64/boot/dts/qcom/hawi.dtsi`) and Motorola Mobility's Android 17 kernel
release `MMI-A172CW.36-19-4` (`[MOTMSM-SM8975]`, GPL-2.0-only — **facts only**; every
Lisp file here is written cleanly from scratch without porting GPL-2.0-only C or DTS
code). Details not directly observed in the release or public manuals are marked
`*(unverified)*`.

## Blocks

| File | Block | Notes |
| --- | --- | --- |
| `gicv3.lisp` | GICv3.1 + ESPI (`qcom-gic`) | Composes `dev.irq.gic:gic` with GICv3 ARE distributor extensions and 8-core GICR redistributors |
| `qtimer.lisp` | QTimer (`qcom-qtimer`) | 19.2 MHz ARM Generic Timer MMIO control (`QTMR_AC`) and frame (`QTMR_V1`) |
| `rpmh.lisp` | RPMh RSC & PDC (`qcom-rpmh`, `qcom-pdc`) | Resource State Coordinator TCS command banks and Power Domain Controller wakeup IRQs |
| `tlmm.lisp` | TLMM (`qcom-tlmm`) | Top-Level Mode Multiplexer pinmux/GPIO bank composing `dev.io.gpio:gpio` (up to 256 GPIOs) |
| `geni.lisp` | QUPv3 / GENI SE (`qcom-geni`) | Generic Interface serial engine (UART/I2C/SPI) composing `dev.io.serial:serial-link` |
| `smmu.lisp` | APPS / GPU SMMU (`qcom-smmu`) | ARM SMMU-500 global register space, SMR/S2CR stream mapping, and context banks |
| `kgsl.lisp` | Adreno KGSL & GMU (`qcom-kgsl`) | Adreno 850 (`0x44051431`) RBBM/CP register window and GMU CX/AO control window |
| `ufs.lisp` | UFSHCI (`qcom-ufs`) | UFS 4.x host controller registers, UIC command handshake, and `:dev.storage.blk` media hook |
| `pcie.lisp` | PCIe RC (`qcom-pcie`) | PCIe Root Complex PARF/DBI/ELBI status composing `dev.bus.pci:pci-cfg` and `pci-irq` |
| `ipcc.lisp` | IPCC / GLINK (`qcom-ipcc`) | Inter-Processor Communication Controller mailbox for APPS/MDSP/ADSP/CDSP/SPSS/AOP/WPSS |
| `soc.lisp` | `qcom-soc` | Composed SM8975 SoC container aggregating all blocks and IRQ lines with zero package globals |

## Contract

- **Zero package globals:** All state resides in `defstruct` instances inheriting from `:dev`.
- **Declarative registers:** Every MMIO window uses `defdevice`, `defdevreg`, and `define-device-access`.
- **No `machine.cmake` or host specifics:** Top-level machine wiring belongs in `src/sys/arm/qcom/`.
