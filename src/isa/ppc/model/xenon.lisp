;;;; xenon.lisp - the PowerPC model of IBM's Xenon (tri-core 64-bit PowerPC with VMX).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 64-bit big-endian PowerPC (PowerISA 2.02) with VMX, 3 cores (2 hardware
;;;; threads each, 6 hardware threads total) at 3.2 GHz, 128-byte cache line
;;;; and reservation granule, 49.875 MHz timebase ([XENIA], [FREE60]).
;;;;
;;;; Shares the Cell PPU's 64-bit PowerISA 2.02 + VMX + left/right vector load/
;;;; store base (:estimate-tables :fctiw-sext :vmx-left-right :ppc64 :vmx :fsqrt).
;;;; VMX128 register bank extensions (vr32..vr127 and D3D pack/unpack/dot ops)
;;;; are not described in src/isa/ppc yet.

(in-package :isa.ppc)

(defmodel xenon :family ppc :isa ppu
  :doc "IBM Xenon: tri-core 64-bit big-endian PowerPC (PowerISA 2.02) with VMX"
  :endian :big
  :xlen 64
  :features (:estimate-tables :fctiw-sext :vmx-left-right :ppc64 :vmx :fsqrt)
  :pvr #x00710500
  :cache-line 128
  :reservation 128
  :clock-hz 3200000000
  :timebase-hz 49875000
  :cores 3)
