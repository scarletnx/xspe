;;;; cdc1604.lisp - the CDC 1604 (and 1604-A, -B, -C): 32768 words of 48 bits, the 62 instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cdc48)

(defcdc48 cdc1604
  :doc "CDC 1604 / 1604-C: A, Q, six index registers, 48-bit one's complement"
  :mwords 32768
  :features ())
