;;;; ss20.lisp - Sun SPARCstation 20 (sun4m MBus) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sun SPARCstation 20 ([SUN4M]): SuperSPARC-II MBus, sun4m IOMMU, Slavio, ESCC, ESP, TCX.
;;;; QEMU SS-20 addresses and ID 0x72 *(unverified)* from [QEMU].

(in-package :sys.sun4m)

(defmodel ss20 :family sun4m :role :machine
  :doc "Sun SPARCstation 20 (SS-20): MBus + Slavio + IOMMU + ESCC + ESP + TCX"
  :features (:sun4m :mbus :slavio :iommu :escc :esp :tcx)
  :machine-id #x72
  :dram-mib 128
  :cpu-hz 75000000
  :fb-width 1024
  :fb-height 768
  :iommu-base #xE0000000
  :slavio-base #xF1000000
  :escc-base #xF1100000
  :esp-base #xEF080000
  :fb-base #xE2000000
  :prom-base #xF0000000
  :reset-pc #xF0000000)
