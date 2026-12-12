;;;; bus.lisp - paged virtual-memory hooks under CDC Cyber 200 / Model 205 (XSPE_CY200_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after state.lisp when a machine sets XSPE_CY200_BUS (src/sys/cy205).
;;;; Routes byte/32-bit/64-bit accesses through notinline cy200-vmem-read{8,32,64} and
;;;; cy200-vmem-write{8,32,64} hooks taking (cpu byte-addr [val]) for page-table translation
;;;; and station-processor channel MMIO.

(in-package :isa.cy200)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *cy200-vmem-bus* t))

(declaim (notinline cy200-vmem-read8 cy200-vmem-read32 cy200-vmem-read64
                    cy200-vmem-write8 cy200-vmem-write32 cy200-vmem-write64))

(defun cy200-vmem-read8 (cpu byte-addr)
  (declare (type cy200 cpu) (type (unsigned-byte 64) byte-addr) (ignore cpu))
  (with-isa (cy200) (mem 8 (wrap 32 byte-addr))))

(defun cy200-vmem-read32 (cpu byte-addr)
  (declare (type cy200 cpu) (type (unsigned-byte 64) byte-addr) (ignore cpu))
  (with-isa (cy200) (mem 32 (wrap 32 byte-addr))))

(defun cy200-vmem-read64 (cpu byte-addr)
  (declare (type cy200 cpu) (type (unsigned-byte 64) byte-addr) (ignore cpu))
  (with-isa (cy200) (mem 64 (wrap 32 byte-addr))))

(defun cy200-vmem-write8 (cpu byte-addr val)
  (declare (type cy200 cpu) (type (unsigned-byte 64) byte-addr) (type (unsigned-byte 8) val) (ignore cpu))
  (with-isa (cy200) (set-mem 8 (wrap 32 byte-addr) val))
  nil)

(defun cy200-vmem-write32 (cpu byte-addr val)
  (declare (type cy200 cpu) (type (unsigned-byte 64) byte-addr) (type (unsigned-byte 32) val) (ignore cpu))
  (with-isa (cy200) (set-mem 32 (wrap 32 byte-addr) val))
  nil)

(defun cy200-vmem-write64 (cpu byte-addr val)
  (declare (type cy200 cpu) (type (unsigned-byte 64) byte-addr) (type (unsigned-byte 64) val) (ignore cpu))
  (with-isa (cy200) (set-mem 64 (wrap 32 byte-addr) val))
  nil)
