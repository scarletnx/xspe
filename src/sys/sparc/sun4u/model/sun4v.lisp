;;;; sun4v.lisp - Sun SPARC64 sun4v virtualised architecture model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; UltraSPARC Architecture 2005 sun4v ([SUN4V-HV], [SPARC9]): sun4v Hypervisor
;;;; API fast traps (ta 0x80..0x86), Sabre/Simba PCI, NS16550A, RTC, ATA, VGA,
;;;; OpenBIOS PROM. QEMU sun4v map *(unverified)* from [QEMU].

(in-package :sys.sun4u)

(defmodel sun4v :family sun4u :role :machine
  :doc "Sun SPARC64 sun4v: Hypervisor API + Sabre/Simba PCI + NS16550A + RTC + ATA + VGA + OpenBIOS"
  :features (:sun4v :hv :sabre :simba :ebus :uart :rtc :ata :vga :openbios)
  :ver #x003E002300000607
  :dram-mib 128
  :cpu-hz 1000000000
  :pbm-base #x000001FE00000000
  :pci-cfg-base #x000001FE01000000
  :pci-io-base #x000001FE02000000
  :uart-base #x000001FE020003F8
  :prom-base #x000001FFF0000000
  :reset-pc #x000001FFF0000000)
