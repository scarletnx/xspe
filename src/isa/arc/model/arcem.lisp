;;;; arcem.lisp - ARCv2 EM model (src/isa/arc/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.arc)

(defmodel arcem :family arc :isa (arc32 arc16) :role :cpu
  :cpu 4 :identity #x50
  :features (:arcv2)
  :doc "ARCv2 EM scalar integer set, the same encodings and state as archs with this model's IDENTITY")
