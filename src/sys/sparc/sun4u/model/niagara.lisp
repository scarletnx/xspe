;;;; niagara.lisp - Sun Fire T2000 (UltraSPARC T1/T2 Niagara sun4v) server model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sun UltraSPARC T1/T2 Niagara ([SUN4V-HV], [SPARC9]): sun4v Hypervisor API
;;;; fast traps, IOB/NCU control registers, NS16550A console at 0x1F10000000,
;;;; RTC, OpenBIOS/OBP PROM at 0xFFF0000000. QEMU niagara bases *(unverified)* [QEMU].

(in-package :sys.sun4u)

(defmodel niagara :family sun4u :role :machine
  :doc "Sun Fire T2000 Niagara (UltraSPARC T1/T2): sun4v HV + IOB/NCU + NS16550A + RTC + PROM"
  :features (:sun4v :niagara :hv :uart :rtc :openbios)
  :ver #x003E002300000607
  :dram-mib 128
  :cpu-hz 1200000000
  :pbm-base #x0000009800000000
  :pci-cfg-base 0
  :pci-io-base 0
  :uart-base #x0000001F10000000
  :prom-base #x000000FFF0000000
  :reset-pc #x000000FFF0000000)
