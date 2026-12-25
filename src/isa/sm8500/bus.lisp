;;;; bus.lisp - Sharp SM8500 16-bit big-endian memory-mapped bus interface.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine defines sm8500-bus-read8 and sm8500-bus-write8 again (notinline)
;;;; to map the 64 KiB address space to SFRs, internal RAM, ROM, cartridge banks,
;;;; VRAM, and external RAM. The DM prefix data-memory hooks default to the main
;;;; bus unless a machine overrides them for external data memory.

(in-package :isa.sm8500)

(defbus sm8500-bus sm8500 :order :be :addr-width 16 :sizes (8) :addr-mask #xFFFF)

(declaim (notinline sm8500-bus-dm-read8 sm8500-bus-dm-write8))

(defun sm8500-bus-dm-read8 (a)
  (declare (type u16 a))
  (sm8500-bus-read8 a))

(defun sm8500-bus-dm-write8 (a v)
  (declare (type u16 a) (type u8 v))
  (sm8500-bus-write8 a v)
  nil)
