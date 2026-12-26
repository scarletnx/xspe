<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Qualcomm Snapdragon ARM64 Machines (`src/sys/arm/qcom`)

Qualcomm Snapdragon mobile SoC machine family (`:sys.arm.qcom`, model family `qcom` of
role `:machine`, built with `-DXSPE_MACHINE=arm/qcom`). Single-revision builds fold all
hardware parameters at compile time (`zero cost`); subscribing multiple revisions via
`-DXSPE_QCOM_MODELS="sm8975;..."` enables runtime selection with `--model N`.

## Supported revisions

| Revision | SoC / Codename | CPU (`isa.a64`) | GPU (`isa.adreno`) | Interrupts / Timer |
| --- | --- | --- | --- | --- |
| `sm8975` (default) | Snapdragon 8 Elite Extreme Gen 6 (`hawi`, Motorola Signature 27 `wukong`) | `oryon3` (2+3+3 Oryon PartNum 3, ARMv9-A EL0–EL3 + MMU) | `a850` (Adreno 850, `0x44051431`, 18 MiB GMEM, 3 slices) | GICv3.1 + ESPI (`0x17000000` / `0x17080000`), QTimer 19.2 MHz (`0x17810000`) |

## Modes and options

<!-- modes -->
Modes: `lle` (the default; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model IDX` | 0 | hardware revision index when multiplexed (`0..15`) |
| `--entry ADDR` | 0 | override start address (`0`: ELF/Image entry or load offset) |
| `--ram MIB` | 256 | guest DDR size in MiB (`32..1024`) |
| `--ufs FILE` | none | optional raw UFS LUN block image |

## Hardware sources

- Motorola Mobility Android 17 kernel release `MMI-A172CW.36-19-4` (`[MOTMSM-SM8975]`,
  GPL-2.0-only — read for hardware facts only; no GPL-2.0-only code is ported).
- Upstream Linux `arch/arm64/boot/dts/qcom/hawi.dtsi` and Arm GICv3.1 / UFSHCI / SMMU-500
  specifications. Any offset, IRQ number, or capability not directly confirmed from the
  release is marked `*(unverified)*` in `model/sm8975.lisp` and `src/dev/soc/qcom/`.
