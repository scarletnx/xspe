;;;; powernv10.lisp - IBM PowerNV POWER10 bare-metal machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; POWER10 OPAL/Skiboot bare-metal platform ([OPAL-SPEC]): XSCOM, PSI Host
;;;; Bridge, LPC bus with NS16550A UART, XIVE2 TIMA, PNOR flash, and PHB5 PCIe.
;;;; QEMU powernv10 physical MMIO bases *(unverified)* from [QEMU].

(in-package :sys.pseries)

(defmodel powernv10 :family pseries :role :machine
  :doc "IBM PowerNV POWER10: OPAL, XSCOM, PSI, LPC UART, XIVE2, PNOR, PHB5"
  :features (:powernv :power10 :xscom :psi :lpc-uart :xive :xive2 :pnor :phb5)
  :pvr #x00800200
  :chip-id #x220DA04980000000
  :dram-mib 256
  :tb-hz 512000000
  :rtas-base 0
  :phb-mmio #x0006030200000000
  :xscom-base #x000603FC00000000
  :lpc-base #x0006030000000000
  :psi-base #x0006030203100000
  :icp-base 0
  :tima-base #x0006030203180000)
