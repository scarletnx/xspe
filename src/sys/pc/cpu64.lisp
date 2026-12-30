;;;; cpu64.lisp - the PC's bus as x86-64 code reads it (IA-32e mode; a build whose CPU model has it).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.x86)

(defun x86-bus-read8 (a) (declare (type u64 a)) (sys.pc::lin-read a 1))
(defun x86-bus-read16 (a) (declare (type u64 a)) (sys.pc::lin-read a 2))
(defun x86-bus-read32 (a) (declare (type u64 a)) (sys.pc::lin-read a 4))
(defun x86-bus-read64 (a)
  (declare (type u64 a))
  (logior (sys.pc::lin-read a 4) (ash (sys.pc::lin-read (wrap 64 (+ a 4)) 4) 32)))
(defun x86-bus-write8 (a v) (declare (type u64 a) (type u8 v)) (sys.pc::lin-write a 1 v))
(defun x86-bus-write16 (a v) (declare (type u64 a) (type u16 v)) (sys.pc::lin-write a 2 v))
(defun x86-bus-write32 (a v) (declare (type u64 a) (type u32 v)) (sys.pc::lin-write a 4 v))
(defun x86-bus-write64 (a v)
  (declare (type u64 a) (type u64 v))
  (let ((p (isa.i386:i386-xlate sys.pc:*cpu* (wrap 64 (+ a 7)) isa.i386::+acc-write+)))
    (declare (type u64 p))
    (unless (= p isa.i386::+no-phys+)
      (sys.pc::lin-write a 4 (wrap 32 v))
      (sys.pc::lin-write (wrap 64 (+ a 4)) 4 (bit-field v 32 32))))
  nil)
