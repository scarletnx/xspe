;;;; bus.lisp - a machine's memory map under Axis CRIS loads, stores and fetches (XSPE_CRIS_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after state.lisp when a machine sets XSPE_CRIS_BUS
;;;; (src/isa/cris/files.cmake). Routes physical reads, writes and fetches
;;;; through cris-bus-read{8,16,32} / cris-bus-write{8,16,32}.

(in-package :isa.cris)

(defbus cris-bus cris :order :le :addr-width 32 :sizes (8 16 32))

(defun-in-place cris-mem-read (nbytes addr)
  "NBYTES (1, 2 or 4) of physical guest memory at ADDR via the machine bus."
  (declare (type (unsigned-byte 8) nbytes) (type (unsigned-byte 32) addr))
  (with-isa (cris)
    (case nbytes
      (1 (mem 8 addr))
      (2 (mem 16 addr))
      (t (mem 32 addr)))))

(defun-in-place cris-mem-write (nbytes addr val)
  "Store the low NBYTES (1, 2 or 4) of VAL to physical guest memory at ADDR via the machine bus."
  (declare (type (unsigned-byte 8) nbytes) (type (unsigned-byte 32) addr val))
  (with-isa (cris)
    (case nbytes
      (1 (set-mem 8 addr (wrap 8 val)))
      (2 (set-mem 16 addr (wrap 16 val)))
      (t (set-mem 32 addr val))))
  nil)
