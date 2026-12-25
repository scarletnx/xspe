;;;; powernv8.lisp - IBM PowerNV POWER8 bare-metal machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; POWER8 OPAL/Skiboot bare-metal platform ([OPAL-SPEC]): XSCOM PCB register
;;;; fabric, PSI Host Bridge, LPC bus with NS16550A UART, XICS ICP, PNOR flash,
;;;; and PHB3 PCIe. QEMU powernv8 physical MMIO bases *(unverified)* from [QEMU].

(in-package :sys.pseries)

(defmodel powernv8 :family pseries :role :machine
  :doc "IBM PowerNV POWER8: OPAL, XSCOM, PSI, LPC UART, XICS, PNOR, PHB3"
  :features (:powernv :power8 :xscom :psi :lpc-uart :xics :pnor :phb3)
  :pvr #x004D0200
  :chip-id #x200EF04980000000
  :dram-mib 256
  :tb-hz 512000000
  :rtas-base 0
  :phb-mmio #x0003FFFE00000000
  :xscom-base #x0003FC0000000000
  :lpc-base #x0003000000000000
  :psi-base #x0003FFFE80000000
  :icp-base #x0003FFFF80000000
  :tima-base 0)
