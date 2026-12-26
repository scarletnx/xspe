<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# s390x CCW Virt (`src/sys/virt/s390x`)

Virtual IBM z/Architecture platform modelled as `:role :machine` revision `ccwvirt` (`s390-ccw-virtio`)
of family `virt_s390x` (`-DXSPE_MACHINE=virt/s390x`, `-DXSPE_VIRT_S390X_MODELS=ccwvirt`).

## Hardware Model

- **CPU**: IBM z/Architecture (`src/isa/s390`, model `zarch`, `XSPE_S390_BUS ON`)
- **Channel Subsystem**: CSS (`src/dev/bus/css`) with VirtIO-CCW control units (`3832h`,
  `src/dev/bus/virtio` CCW transport):
  - Devno `0000h`: VirtIO-blk (`src/dev/storage/virtblk`)
  - Devno `0001h`: VirtIO-rng (`src/dev/crypto/virtrng`)
  - Devno `0002h`: VirtIO-net (`src/dev/net/virtnet`)
- **Hypercalls & Console**:
  - SCLP (`SERVC` `B220h`): `READ_SCP_INFO`, `WRITE_EVENT_MASK`, `WRITE_EVENT_DATA` (ASCII console
    to stdout), `READ_EVENT_DATA`
  - `DIAG 500h` subcode 3 (`KVM_S390_VIRTIO_CCW_NOTIFY`) -> `vio-ccw-notify`
  - `DIAG 308h` IPL/reset/shutdown
- **Boot / IPL**: ELF64 (`EM_S390`) or raw kernel image loaded at `0x10000` with lowcore IPL PSW
  and parmblock at `0x10400`.

## References

- IBM z/Architecture Principles of Operation (`[ZARCHPOP]`), OASIS VirtIO 1.2 Section 4.3
  ("Virtio Over Channel I/O", `[VIRTIO12]`).
- QEMU `s390-ccw-virtio` SCLP codes, `DIAG 500h` / `DIAG 308h` conventions and lowcore parmblock
  offsets follow QEMU's `hw/s390x/` *(unverified)* `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--drive FILE` | none | raw disk image for VirtIO-CCW blk (devno 0000) |
| `--ram MIB` | none | guest storage size in MiB (default 128) |
| `--model IDX` | none | active machine revision index |
