;;;; simhdev.lisp - OpenSIMH retro S-100 / classic-mini expansion bus module for PC/ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Maps OpenSIMH's classic retro S-100 and Intel/minicomputer peripherals into
;;;; clean non-overlapping ISA I/O ports (#x0280..#x02FF, ISA IRQ 5):
;;;;   #x0280..#x02BF : dev.bus.s100         (IEEE-696 / Altair S-100 backplane & front panel)
;;;;   #x02C0..#x02C1 : dev.io.i8251         (Intel 8251A USART)
;;;;   #x02D0..#x02DF : dev.storage.simhdisk (Altair 88-DCDD / Tarbell / iSBC-202 disk controller)
;;;;   #x02E0..#x02FF : dev.io.ttysimh       (Classic TTY/PTR/PTP/LPT/CDR controller)

(in-package :sys.pc)

(declaim (type dev.bus.s100:s100 *s100*)
         (type dev.io.i8251:i8251 *i8251*)
         (type dev.storage.simhdisk:simhdisk *simhdisk*)
         (type dev.io.ttysimh:ttysimh *ttysimh*))

(defparameter *s100* (dev.bus.s100:make-s100))
(defparameter *i8251* (dev.io.i8251:make-i8251))
(defparameter *simhdisk* (dev.storage.simhdisk:make-simhdisk))
(defparameter *ttysimh* (dev.io.ttysimh:make-ttysimh))

(defun pc-simh-reset ()
  "Reset S-100 backplane, Intel 8251A USART, SIMH disk, and classic TTY controllers."
  (dev.bus.s100:s100-reset *s100*)
  (dev.io.i8251:i8251-reset *i8251*)
  (dev.storage.simhdisk:simhdisk-reset *simhdisk*)
  (dev.io.ttysimh:ttysimh-reset *ttysimh*)
  nil)

(defun pc-simh-tick (cycles)
  "Advance retro S-100/classic-mini peripherals by CYCLES."
  (declare (type u32 cycles))
  (dev.bus.s100:s100-tick *s100* cycles)
  (dev.io.i8251:i8251-tick *i8251* cycles)
  (dev.storage.simhdisk:simhdisk-tick *simhdisk* cycles)
  (dev.io.ttysimh:ttysimh-tick *ttysimh* cycles)
  nil)

(defun pc-simh-irq-p ()
  "1 if any wired S-100 / i8251 / simhdisk / ttysimh device raises an interrupt, else 0."
  (if (or (/= (dev.bus.s100:s100-irq-p *s100*) 0)
          (/= (dev.io.i8251:i8251-irq-p *i8251*) 0)
          (/= (dev.storage.simhdisk:simhdisk-irq-p *simhdisk*) 0)
          (/= (dev.io.ttysimh:ttysimh-irq-p *ttysimh*) 0))
      1
      0))

(defun pc-simh-port-p (port)
  (declare (type u32 port))
  (and (>= port #x280) (<= port #x2FF)))

(defun pc-simh-io-read (port size)
  (declare (type u32 port size) (ignorable size))
  (cond
    ((and (>= port #x280) (< port #x2C0))
     (dev.bus.s100:s100-read *s100* (logand (- port #x280) #x3C)))
    ((and (>= port #x2C0) (<= port #x2C1))
     (dev.io.i8251:i8251-read *i8251* (- port #x2C0)))
    ((and (>= port #x2D0) (< port #x2E0))
     (dev.storage.simhdisk:simhdisk-read *simhdisk* (logand (ash (- port #x2D0) 2) #x3C)))
    ((and (>= port #x2E0) (< port #x300))
     (dev.io.ttysimh:ttysimh-read *ttysimh* (logand (- port #x2E0) #x1E)))
    (t #xFF)))

(defun pc-simh-io-write (port size v)
  (declare (type u32 port size v) (ignorable size))
  (cond
    ((and (>= port #x280) (< port #x2C0))
     (dev.bus.s100:s100-write *s100* (logand (- port #x280) #x3C) v))
    ((and (>= port #x2C0) (<= port #x2C1))
     (dev.io.i8251:i8251-write *i8251* (- port #x2C0) (logand v #xFF))
     (let ((c (dev.io.i8251:i8251-take-tx *i8251*)))
       (declare (type u32 c))
       (when (/= c 0) (host-write-char (logand c #xFF)))))
    ((and (>= port #x2D0) (< port #x2E0))
     (dev.storage.simhdisk:simhdisk-write *simhdisk* (logand (ash (- port #x2D0) 2) #x3C) v))
    ((and (>= port #x2E0) (< port #x300))
     (dev.io.ttysimh:ttysimh-write *ttysimh* (logand (- port #x2E0) #x1E) (logand v #xFFFF)))
    (t nil))
  nil)
