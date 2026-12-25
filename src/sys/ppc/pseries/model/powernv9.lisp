;;;; powernv9.lisp - IBM PowerNV POWER9 bare-metal machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; POWER9 OPAL/Skiboot bare-metal platform ([POWER9-UM], [OPAL-SPEC]): XSCOM,
;;;; PSI Host Bridge, LPC bus with NS16550A UART, XIVE TIMA, PNOR flash, and
;;;; PHB4 PCIe. QEMU powernv9 physical MMIO bases *(unverified)* from [QEMU].

(in-package :sys.pseries)

(defmodel powernv9 :family pseries :role :machine
  :doc "IBM PowerNV POWER9: OPAL, XSCOM, PSI, LPC UART, XIVE, PNOR, PHB4"
  :features (:powernv :power9 :xscom :psi :lpc-uart :xive :pnor :phb4)
  :pvr #x004E1202
  :chip-id #x220D104980000000
  :dram-mib 256
  :tb-hz 512000000
  :rtas-base 0
  :phb-mmio #x0006030200000000
  :xscom-base #x000603FC00000000
  :lpc-base #x0006030000000000
  :psi-base #x0006030203100000
  :icp-base 0
  :tima-base #x0006030203180000)
