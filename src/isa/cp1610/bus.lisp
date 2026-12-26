;;;; bus.lisp - General Instrument CP1610 16-bit word memory and BEXT bus callbacks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Machines redefine these notinline callbacks to wire the 64K-word (16-bit)
;;;; CP1610 address space and external branch condition pins (EBCA0..3).
;;;; Defaults back onto core's flat guest memory at byte offset (* 2 word-addr)
;;;; so standalone ISA tests run without a machine.

(in-package :isa.cp1610)

(declaim (notinline cp1610-read16 cp1610-write16 cp1610-bext))

(defun cp1610-read16 (addr)
  "read 16-bit word at CP1610 word address ADDR (0000h..FFFFh)"
  (declare (type u16 addr))
  (mem-read 16 (ash (the u32 addr) 1) :be))

(defun cp1610-write16 (addr val)
  "write 16-bit word VAL to CP1610 word address ADDR (0000h..FFFFh)"
  (declare (type u16 addr val))
  (mem-write 16 (ash (the u32 addr) 1) val :be)
  nil)

(defun cp1610-bext (code)
  "read external branch condition EBCA0..3 for BEXT CODE (0..15) -> 1 if true, else 0"
  (declare (type u8 code) (ignore code))
  0)
