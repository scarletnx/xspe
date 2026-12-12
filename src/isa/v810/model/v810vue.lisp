;;;; v810vue.lisp - NEC V810 + VUE extended model (adds XB, XH, REV, MPYHW under 0x3E).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

(defmodel v810vue :family v810 :isa v810
  :doc "NEC V810 + VUE: standard V810 plus XB, XH, REV and MPYHW extended opcodes"
  :features (:v810 :vue))
