;;;; archs.lisp - ARCv2 HS model (src/isa/arc/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.arc)

;; :cpu is ARC_OPCODE_ARCv2HS (binutils include/opcode/arc.h). :identity is the
;; value LR of IDENTITY returns. The low byte is a remembered ARCVER, not a
;; number quoted from a manual in this tree (src/isa/arc/README.md).
(defmodel archs :family arc :isa (arc32 arc16) :role :cpu
  :cpu 8 :identity #x52
  :features (:arcv2)
  :doc "ARCv2 HS scalar integer set: 16-bit and 32-bit encodings, little-endian data, middle-endian instructions")
