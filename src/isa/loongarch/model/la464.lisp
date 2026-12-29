;;;; la464.lisp - the Loongson LA464 core, the CPU of QEMU's LoongArch virt machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [QEMU] target/loongarch/cpu.c loongarch_la464_initfn: LAM but no LAM_BH, LAMCAS,
;;;; LLACQ_SCREL or FRECIPE (the LA664 has those). LSX and LASX, which the core has,
;;;; are not named while their semantics are not in this ISA; nor are LBT and LVZ,
;;;; which QEMU does not model.

(in-package :isa.loongarch)

(defmodel la464 :family loongarch :isa loongarch
  :doc "Loongson LA464 (3A5000): LA64, FP, F, D, LAM, CRC, IOCSR, LSPW"
  :features (:base :la64 :fp :f :d :lam :crc :iocsr :lspw))
