;;;; a8pkg.lisp - the PRESENT package of a build whose GPU host is an Adreno through KGSL (XSPE_GPU=adreno).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; i9pkg.lisp's sibling: what SX's grv sink (sxgrv.lisp) and the kernels' tests (tests/grv/kernels.lisp) are
;;;; written in. The presenter itself (a frame on the window's scanout buffers: src/isa/adreno/present.lisp and
;;;; compute.lisp) comes with XSPE_GPU=adreno's kit.

(defpackage :present
  (:use :cl :core :isa.adreno))
