;;;; simhdev.lisp - OpenSIMH CDC 1604/3000 channel peripherals wired into src/sys/cdc48.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wires dev.bus.cdcchan (configured to 24-bit on 3300 or 48-bit on 1604/3600),
;;;; dev.storage.cdc6681 (disk + tape), dev.io.cdccon (console/card/printer), and
;;;; dev.io.ttysimh (operator TTY) into the CDC 1604 and 3000 series shared base.

(in-package :sys.cdc48)

(declaim (type dev.bus.cdcchan:cdcchan *cdc48-chan*)
         (type dev.storage.cdc6681:cdc6681 *cdc48-6681*)
         (type dev.io.cdccon:cdccon *cdc48-con*)
         (type dev.io.ttysimh:ttysimh *cdc48-tty*))

(defvar *cdc48-chan* (dev.bus.cdcchan:make-cdcchan))
(defvar *cdc48-6681* (dev.storage.cdc6681:make-cdc6681))
(defvar *cdc48-con* (dev.io.cdccon:make-cdccon))
(defvar *cdc48-tty* (dev.io.ttysimh:make-ttysimh))

(defun cdc48-simh-reset ()
  "Reset OpenSIMH CDC channel, 6681 disk/tape, console/unit-record, and TTY controllers."
  (dev.bus.cdcchan:cdcchan-reset *cdc48-chan*)
  (let ((w (if (= (cdc48-word-bits) 24) dev.bus.cdcchan:+cdcchan-w24+ dev.bus.cdcchan:+cdcchan-w48+)))
    (declare (type u32 w))
    (loop for c from 1 to 6 do
      (dev.bus.cdcchan:cdcchan-set-width *cdc48-chan* c w)))
  (dev.bus.cdcchan:cdcchan-set-equip *cdc48-chan* 1 1)
  (dev.bus.cdcchan:cdcchan-set-equip *cdc48-chan* 2 2)
  (dev.bus.cdcchan:cdcchan-set-equip *cdc48-chan* 3 3)
  (dev.bus.cdcchan:cdcchan-set-equip *cdc48-chan* 4 4)
  (dev.storage.cdc6681:cdc6681-reset *cdc48-6681*)
  (dev.io.cdccon:cdccon-reset *cdc48-con*)
  (dev.io.ttysimh:ttysimh-reset *cdc48-tty*)
  nil)

(defun cdc48-simh-tick (cycles)
  "Advance wired OpenSIMH CDC peripherals by CYCLES."
  (declare (type u32 cycles))
  (dev.bus.cdcchan:cdcchan-tick *cdc48-chan* cycles)
  (dev.storage.cdc6681:cdc6681-tick *cdc48-6681* cycles)
  (dev.io.cdccon:cdccon-tick *cdc48-con* cycles)
  (dev.io.ttysimh:ttysimh-tick *cdc48-tty* cycles)
  nil)

(defun cdc48-simh-irq-p ()
  "1 if any wired OpenSIMH CDC peripheral asserts an interrupt, else 0."
  (if (or (/= (dev.bus.cdcchan:cdcchan-irq-p *cdc48-chan*) 0)
          (/= (dev.storage.cdc6681:cdc6681-irq-p *cdc48-6681*) 0)
          (/= (dev.io.cdccon:cdccon-irq-p *cdc48-con*) 0)
          (/= (dev.io.ttysimh:ttysimh-irq-p *cdc48-tty*) 0))
      1
      0))

(defun cdc48-simh-read (slot off)
  "Register read on OpenSIMH peripheral SLOT (0=cdcchan, 1=cdc6681, 2=cdccon, 3=ttysimh) at OFF."
  (declare (type u32 slot off))
  (case slot
    (0 (dev.bus.cdcchan:cdcchan-read *cdc48-chan* off))
    (1 (dev.storage.cdc6681:cdc6681-read *cdc48-6681* off))
    (2 (dev.io.cdccon:cdccon-read *cdc48-con* off))
    (3 (dev.io.ttysimh:ttysimh-read *cdc48-tty* off))
    (otherwise 0)))

(defun cdc48-simh-write (slot off v)
  "Register write on OpenSIMH peripheral SLOT (0=cdcchan, 1=cdc6681, 2=cdccon, 3=ttysimh) at OFF."
  (declare (type u32 slot off v))
  (case slot
    (0 (dev.bus.cdcchan:cdcchan-write *cdc48-chan* off v))
    (1 (dev.storage.cdc6681:cdc6681-write *cdc48-6681* off v))
    (2 (dev.io.cdccon:cdccon-write *cdc48-con* off v))
    (3 (dev.io.ttysimh:ttysimh-write *cdc48-tty* off v))
    (otherwise nil))
  nil)
