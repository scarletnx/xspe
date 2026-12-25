;;;; voyager.lisp - Sun SPARCstation Voyager (sun4m) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sun SPARCstation Voyager ([SUN4M]): microSPARC-II, sun4m IOMMU, Slavio, ESCC, ESP, TCX.
;;;; QEMU Voyager addresses *(unverified)* from [QEMU].

(in-package :sys.sun4m)

(defmodel voyager :family sun4m :role :machine
  :doc "Sun SPARCstation Voyager: Slavio + IOMMU + ESCC + ESP + TCX"
  :features (:sun4m :slavio :iommu :escc :esp :tcx)
  :machine-id #x80
  :dram-mib 128
  :cpu-hz 60000000
  :fb-width 1024
  :fb-height 768
  :iommu-base #x10000000
  :slavio-base #x71000000
  :escc-base #x71100000
  :esp-base #x78800000
  :fb-base #x50000000
  :prom-base #x70000000
  :reset-pc #x70000000)
