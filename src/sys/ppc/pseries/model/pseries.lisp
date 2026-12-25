;;;; pseries.lisp - IBM pSeries sPAPR / LoPAPR paravirtualised PowerPC64 machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; LoPAPR hypervisor environment ([LOPAPR]): sPAPR hypercalls (sc 1), VIO VTY
;;;; serial console, RTAS firmware services, XICS/XIVE interrupt controller, and
;;;; sPAPR PHB PCI bridge. Default MMIO bases and PVR *(unverified)* from [QEMU].

(in-package :sys.pseries)

(defmodel pseries :family pseries :role :machine
  :doc "IBM pSeries (LoPAPR/sPAPR): hypercalls, VIO VTY, RTAS, XICS/XIVE, PCI"
  :features (:spapr :vio-vty :rtas :xics :xive :spapr-pci)
  :pvr #x004E1202
  :chip-id 0
  :dram-mib 256
  :tb-hz 512000000
  :rtas-base #x0F000000
  :phb-mmio #x200080000000
  :xscom-base 0
  :lpc-base 0
  :psi-base 0
  :icp-base 0
  :tima-base 0)
