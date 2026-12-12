;;;; bus.lisp - a machine's memory and I/O port bus under the NEC V810 (XSPE_V810_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after state.lisp when a machine sets XSPE_V810_BUS (e.g. src/sys/pcfx).
;;;; Routes memory accesses (LD.*/ST.*/CAXI/fetch/bit-string) through v810-bus-read{8,16,32}
;;;; and v810-bus-write{8,16,32}, and separate V810 I/O space (M/IO# low: IN.*/OUT.*)
;;;; through v810-io-read{8,16,32} and v810-io-write{8,16,32}. Defaults fall back to the
;;;; flat memory so ISA tests remain unaffected.

(in-package :isa.v810)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *v810-io-bus* t))

(defbus v810-bus v810 :order :le :addr-width 32 :sizes (8 16 32))

(declaim (notinline v810-io-read8 v810-io-read16 v810-io-read32
                    v810-io-write8 v810-io-write16 v810-io-write32))

(defun v810-io-read8 (a)
  (declare (type u32 a))
  (v810-bus-read8 a))

(defun v810-io-read16 (a)
  (declare (type u32 a))
  (v810-bus-read16 a))

(defun v810-io-read32 (a)
  (declare (type u32 a))
  (v810-bus-read32 a))

(defun v810-io-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (v810-bus-write8 a v)
  nil)

(defun v810-io-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (v810-bus-write16 a v)
  nil)

(defun v810-io-write32 (a v)
  (declare (type u32 a) (type u32 v))
  (v810-bus-write32 a v)
  nil)
