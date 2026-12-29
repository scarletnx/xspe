;;;; ged.lisp - ACPI's generic event device: the event selector, and the hardware-reduced sleep and reset registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [QEMU] (hw/acpi/generic_event_device.c and its header). Two windows:
;;;;
;;;;   events      0  SEL        32 bits: the events that wait, all taken by the read; DEV-IRQ pulses with a new one
;;;;   registers   0  SLEEP_CTL  8 bits: SLP_TYP in bits 4:2, SLP_EN bit 5. Type 5 with SLP_EN (34h) is the power off
;;;;               1  SLEEP_STS  written without an effect
;;;;               2  RESET      42h restarts the machine
;;;;
;;;; The registers read 0. The windows of memory, processor and PCI hotplug are not described.

(in-package :dev.misc.ged)

(defconstant +ged-none+ 0)
(defconstant +ged-power-off+ 1)
(defconstant +ged-restart+ 2)

(defstruct (ged (:include dev) (:conc-name ged-))
  (sel 0 :type u32)
  (action +ged-none+ :type u32))

(defun ged-reset (g)
  (declare (type ged g))
  (dev-reset g)
  (setf (ged-sel g) 0 (ged-action g) +ged-none+)
  nil)

(defun ged-signal (g events)
  "the EVENTS happen: the machine pulses the interrupt"
  (declare (type ged g) (type u32 events))
  (setf (ged-sel g) (logior (ged-sel g) events))
  nil)

(defun ged-event-read (g off)
  (declare (type ged g) (type u32 off))
  (if (= off 0) (prog1 (ged-sel g) (setf (ged-sel g) 0)) 0))

(defun ged-register-write (g off v)
  "the byte register OFF written V"
  (declare (type ged g) (type u32 off v))
  (cond ((and (= off 0) (logbitp 5 v) (= (ldb (byte 3 2) v) 5)) (setf (ged-action g) +ged-power-off+))
        ((and (= off 2) (= (logand v #xFF) #x42)) (setf (ged-action g) +ged-restart+)))
  nil)

(defun ged-take-action (g)
  "what the guest asked of the machine: +GED-NONE+, +GED-POWER-OFF+ or +GED-RESTART+"
  (declare (type ged g))
  (prog1 (ged-action g) (setf (ged-action g) +ged-none+)))
