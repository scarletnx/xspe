;;;; bus.lisp - segmented PVA virtual memory hooks under CDC Cyber 180 (XSPE_CY180_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after state.lisp when a machine sets XSPE_CY180_BUS (src/sys/cy180).
;;;; Routes every memory load, store, and instruction fetch through notinline
;;;; cy180-vmem-read{8,16,32,64} / cy180-vmem-write{8,16,32,64} hooks taking
;;;; (cpu pva [val]) so the machine's MMU can perform ring, segment-descriptor,
;;;; and page-table translation and raise protection or segment faults directly.

(in-package :isa.cy180)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *cy180-vmem-bus* t))

(declaim (notinline cy180-vmem-read8 cy180-vmem-read16 cy180-vmem-read32 cy180-vmem-read64
                    cy180-vmem-write8 cy180-vmem-write16 cy180-vmem-write32 cy180-vmem-write64))

(defun cy180-vmem-read8 (cpu pva)
  (declare (type cy180 cpu) (type (unsigned-byte 64) pva) (ignore cpu))
  (with-isa (cy180) (mem 8 (wrap 32 pva))))

(defun cy180-vmem-read16 (cpu pva)
  (declare (type cy180 cpu) (type (unsigned-byte 64) pva) (ignore cpu))
  (with-isa (cy180) (mem 16 (wrap 32 pva))))

(defun cy180-vmem-read32 (cpu pva)
  (declare (type cy180 cpu) (type (unsigned-byte 64) pva) (ignore cpu))
  (with-isa (cy180) (mem 32 (wrap 32 pva))))

(defun cy180-vmem-read64 (cpu pva)
  (declare (type cy180 cpu) (type (unsigned-byte 64) pva) (ignore cpu))
  (with-isa (cy180) (mem 64 (wrap 32 pva))))

(defun cy180-vmem-write8 (cpu pva val)
  (declare (type cy180 cpu) (type (unsigned-byte 64) pva) (type (unsigned-byte 8) val) (ignore cpu))
  (with-isa (cy180) (set-mem 8 (wrap 32 pva) val))
  nil)

(defun cy180-vmem-write16 (cpu pva val)
  (declare (type cy180 cpu) (type (unsigned-byte 64) pva) (type (unsigned-byte 16) val) (ignore cpu))
  (with-isa (cy180) (set-mem 16 (wrap 32 pva) val))
  nil)

(defun cy180-vmem-write32 (cpu pva val)
  (declare (type cy180 cpu) (type (unsigned-byte 64) pva) (type (unsigned-byte 32) val) (ignore cpu))
  (with-isa (cy180) (set-mem 32 (wrap 32 pva) val))
  nil)

(defun cy180-vmem-write64 (cpu pva val)
  (declare (type cy180 cpu) (type (unsigned-byte 64) pva) (type (unsigned-byte 64) val) (ignore cpu))
  (with-isa (cy180) (set-mem 64 (wrap 32 pva) val))
  nil)
