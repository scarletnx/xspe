;;;; la464bt.lisp - the LA464 core with its binary translation and virtualisation extensions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The core has LBT and LVZ ([LNXLBT], [LNXKVM] run on it), and QEMU's la464 does not. Loongson does not publish
;;;; them, so most of LBT's x86 half has a body and the rest is refused by name (lbt.lisp). CPUCFG word 2 does not
;;;; announce either: a guest that follows it does not meet a refused instruction.

(in-package :isa.loongarch)

(defmodel la464bt :family loongarch :isa loongarch
  :doc "Loongson LA464 with LBT and LVZ as far as public sources go"
  :features (:base :la64 :fp :f :d :lam :crc :iocsr :lspw :lsx :lasx :lbt :lvz :undoc))
