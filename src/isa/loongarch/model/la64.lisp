;;;; la64.lisp - LoongArch64 full scalar model (357 scalar instructions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.loongarch)

(defmodel la64 :family loongarch :isa loongarch
  :doc "LoongArch64 full scalar model (base, LA64, FP, F, D, LAM, LAM-BH, LAMCAS, LLACQ, CRC, IOCSR, FRECIPE, LSPW)"
  :features (:base :la64 :fp :f :d :lam :lam-bh :lamcas :llacq :crc :iocsr :frecipe :lspw))
