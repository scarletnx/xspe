;;;; bus.lisp - a machine's memory map under MicroBlaze loads, stores and fetches (XSPE_MICROBLAZE_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after state.lisp when a machine sets XSPE_MICROBLAZE_BUS
;;;; (src/isa/microblaze/files.cmake). Routes physical reads, writes and
;;;; instruction fetches through mb-bus-read{8,16,32} / mb-bus-write{8,16,32},
;;;; which the machine redefines (DEFBUSMAP).

(in-package :isa.microblaze)

(defbus mb-bus microblaze
  :order (feature-case (:little-endian :le) (t :be))
  :addr-width 32
  :sizes (8 16 32))

(defun mb-load (n addr)
  "Load N-bit value from physical ADDR via the machine bus in native byte order."
  (declare (type (unsigned-byte 8) n) (type (unsigned-byte 32) addr))
  (case n
    (8 (mb-bus-read8 addr))
    (16 (mb-bus-read16 addr))
    (t (mb-bus-read32 addr))))

(defun mb-load-rev (n addr)
  "Load N-bit value from physical ADDR via the machine bus in reversed byte order."
  (declare (type (unsigned-byte 8) n) (type (unsigned-byte 32) addr))
  (case n
    (8 (mb-bus-read8 addr))
    (16 (bswap 16 (mb-bus-read16 addr)))
    (t (bswap 32 (mb-bus-read32 addr)))))

(defun mb-store (n addr val)
  "Store N-bit VAL to physical ADDR via the machine bus in native byte order."
  (declare (type (unsigned-byte 8) n) (type (unsigned-byte 32) addr val))
  (case n
    (8 (mb-bus-write8 addr (wrap 8 val)))
    (16 (mb-bus-write16 addr (wrap 16 val)))
    (t (mb-bus-write32 addr (wrap 32 val))))
  nil)

(defun mb-store-rev (n addr val)
  "Store N-bit VAL to physical ADDR via the machine bus in reversed byte order."
  (declare (type (unsigned-byte 8) n) (type (unsigned-byte 32) addr val))
  (case n
    (8 (mb-bus-write8 addr (wrap 8 val)))
    (16 (mb-bus-write16 addr (bswap 16 (wrap 16 val))))
    (t (mb-bus-write32 addr (bswap 32 (wrap 32 val)))))
  nil)
