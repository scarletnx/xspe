;;;; sun4u.lisp - Sun UltraSPARC IIi (sun4u) workstation/server model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sun UltraSPARC IIi ([US2I-UM], [SPARC9]): Sabre (U2P) PCI host bridge,
;;;; dual Simba APB PCI-PCI bridges, EBus NS16550A UART, MC146818 RTC, CMD646
;;;; PCI ATA, PCI VGA, OpenBIOS PROM. QEMU sun4u bases *(unverified)* [QEMU].

(in-package :sys.sun4u)

(defmodel sun4u :family sun4u :role :machine
  :doc "Sun SPARC64 sun4u: Sabre/Simba PCI + NS16550A + RTC + ATA + VGA + OpenBIOS"
  :features (:sun4u :sabre :simba :ebus :uart :rtc :ata :vga :openbios)
  :ver #x0017001100000407
  :dram-mib 128
  :cpu-hz 333000000
  :pbm-base #x000001FE00000000
  :pci-cfg-base #x000001FE01000000
  :pci-io-base #x000001FE02000000
  :uart-base #x000001FE020003F8
  :prom-base #x000001FFF0000000
  :reset-pc #x000001FFF0000000)
