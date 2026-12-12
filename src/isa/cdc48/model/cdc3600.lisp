;;;; cdc3600.lisp - the CDC 3600: 262,144 words (8 x 32K banks) of 48-bit one's-complement core,
;;;;                Operand/Instruction bank registers (OB, IB) and storage-protect bounds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cdc48)

(defcdc48 cdc3600
  :doc "CDC 3600: 48-bit one's complement with 8x32K banked core (262,144 words), OB/IB bank registers and storage protect"
  :mwords 262144
  :features (:banked))
