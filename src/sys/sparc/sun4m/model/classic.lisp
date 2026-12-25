;;;; classic.lisp - Sun SPARCclassic (sun4m) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sun SPARCclassic ([SUN4M]): microSPARC, sun4m IOMMU, Slavio, ESCC, ESP, CG3.
;;;; QEMU SPARCClassic addresses *(unverified)* from [QEMU].

(in-package :sys.sun4m)

(defmodel classic :family sun4m :role :machine
  :doc "Sun SPARCclassic (SPARCClassic): Slavio + IOMMU + ESCC + ESP + CG3"
  :features (:sun4m :slavio :iommu :escc :esp :cg3)
  :machine-id #x80
  :dram-mib 128
  :cpu-hz 50000000
  :fb-width 1024
  :fb-height 768
  :iommu-base #x10000000
  :slavio-base #x71000000
  :escc-base #x71100000
  :esp-base #x78800000
  :fb-base #x50000000
  :prom-base #x70000000
  :reset-pc #x70000000)
