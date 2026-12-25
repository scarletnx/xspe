;;;; ss600mp.lisp - Sun SPARCserver 600MP (sun4m MBus/VME) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sun SPARCserver 600MP ([SUN4M]): MBus/VME, sun4m IOMMU, Slavio, ESCC, ESP, CG3.
;;;; QEMU SS-600MP addresses and ID 0x71 *(unverified)* from [QEMU].

(in-package :sys.sun4m)

(defmodel ss600mp :family sun4m :role :machine
  :doc "Sun SPARCserver 600MP (SS-600MP): MBus/VME + Slavio + IOMMU + ESCC + ESP + CG3"
  :features (:sun4m :mbus :slavio :iommu :escc :esp :cg3)
  :machine-id #x71
  :dram-mib 128
  :cpu-hz 40000000
  :fb-width 1024
  :fb-height 768
  :iommu-base #xE0000000
  :slavio-base #xF1000000
  :escc-base #xF1100000
  :esp-base #xEF080000
  :fb-base #xE2000000
  :prom-base #xF0000000
  :reset-pc #xF0000000)
