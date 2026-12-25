;;;; bamboo.lisp - AMCC Bamboo (PowerPC 440EP) evaluation board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; AMCC Bamboo PPC440EP ([PPC440UM]): UIC interrupt controller, NS16550A UART
;;;; at 0xEF600300, PCI config at 0xEEC00000/0xEEC00004, NOR flash at 0xFFC00000.
;;;; QEMU bamboo physical map *(unverified)* from [QEMU].

(in-package :sys.ppcemb)

(defmodel bamboo :family ppcemb :role :machine
  :doc "AMCC Bamboo (PPC440EP): UIC, NS16550A, PCI, CFI flash"
  :features (:ppc440 :uic :uart-mmio :pci :pflash)
  :pvr #x422218D3
  :dram-mib 128
  :cpu-hz 400000000
  :tb-hz 400000000
  :ccsr-base 0
  :uart-base #xEF600300
  :uart-stride 1
  :isa-io-base 0
  :pci-cfg-addr #xEEC00000
  :pci-cfg-data #xEEC00004
  :intc-base #xEF600000
  :flash-base #xFFC00000
  :flash-size #x00400000
  :reset-pc #xFFFFFFFC)
