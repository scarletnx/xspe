;;;; ref405ep.lisp - AMCC Ref405EP (PowerPC 405EP) evaluation board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; AMCC Ref405EP ([PPC440UM]): UIC interrupt controller, NS16550A UART at
;;;; 0xEF600300, NOR flash at 0xFFF80000. QEMU ref405ep map *(unverified)* from [QEMU].

(in-package :sys.ppcemb)

(defmodel ref405ep :family ppcemb :role :machine
  :doc "AMCC Ref405EP (PPC405EP): UIC, NS16550A, CFI flash"
  :features (:ppc405 :uic :uart-mmio :pflash)
  :pvr #x51210950
  :dram-mib 64
  :cpu-hz 200000000
  :tb-hz 200000000
  :ccsr-base 0
  :uart-base #xEF600300
  :uart-stride 1
  :isa-io-base 0
  :pci-cfg-addr 0
  :pci-cfg-data 0
  :intc-base #xEF600000
  :flash-base #xFFF80000
  :flash-size #x00080000
  :reset-pc #xFFFFFFFC)
