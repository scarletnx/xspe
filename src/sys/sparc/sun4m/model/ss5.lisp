;;;; ss5.lisp - Sun SPARCstation 5 (sun4m) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sun SPARCstation 5 ([SUN4M]): microSPARC-II, sun4m IOMMU, Slavio intctl/timer/misc,
;;;; M48T08 NVRAM, dual Z8530 ESCC, NCR 53C9x ESP SCSI, TCX framebuffer.
;;;; QEMU SS-5 physical addresses and machine ID 0x80 *(unverified)* from [QEMU].

(in-package :sys.sun4m)

(defmodel ss5 :family sun4m :role :machine
  :doc "Sun SPARCstation 5 (SS-5): Slavio + IOMMU + ESCC + ESP + TCX"
  :features (:sun4m :slavio :iommu :escc :esp :tcx)
  :machine-id #x80
  :dram-mib 128
  :cpu-hz 110000000
  :fb-width 1024
  :fb-height 768
  :iommu-base #x10000000
  :slavio-base #x71000000
  :escc-base #x71100000
  :esp-base #x78800000
  :fb-base #x50000000
  :prom-base #x70000000
  :reset-pc #x70000000)
