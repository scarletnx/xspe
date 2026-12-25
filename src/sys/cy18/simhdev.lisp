;;;; simhdev.lisp - OpenSIMH CDC peripherals wired to the Cyber 18 / 1700 A/Q channel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A/Q channel equipment numbers (Q bits 10-7, alongside equipment 1 = 1711/1713 TTY):
;;;;   2 : dev.bus.cdcchan     (channel controller registers, Q bits 5-0 = byte offset)
;;;;   3 : dev.storage.cdc6681 (6681 disk + tape controller)
;;;;   4 : dev.io.cdccon       (DD60/6602 console, card reader/punch, printer)
;;;;   5 : dev.io.ttysimh      (SIMH operator TTY)

(in-package :sys.cy18)

(declaim (type dev.bus.cdcchan:cdcchan *cy18-chan*)
         (type dev.storage.cdc6681:cdc6681 *cy18-6681*)
         (type dev.io.cdccon:cdccon *cy18-con*)
         (type dev.io.ttysimh:ttysimh *cy18-tty*))

(defvar *cy18-chan* (dev.bus.cdcchan:make-cdcchan))
(defvar *cy18-6681* (dev.storage.cdc6681:make-cdc6681))
(defvar *cy18-con* (dev.io.cdccon:make-cdccon))
(defvar *cy18-tty* (dev.io.ttysimh:make-ttysimh))

(defun cy18-simh-reset ()
  "Reset all wired OpenSIMH CDC peripherals on the Cyber 18 A/Q channel."
  (dev.bus.cdcchan:cdcchan-reset *cy18-chan*)
  (dev.storage.cdc6681:cdc6681-reset *cy18-6681*)
  (dev.io.cdccon:cdccon-reset *cy18-con*)
  (dev.io.ttysimh:ttysimh-reset *cy18-tty*)
  nil)

(defun cy18-simh-tick (cycles)
  "Advance wired OpenSIMH CDC peripherals by CYCLES."
  (declare (type u32 cycles))
  (dev.bus.cdcchan:cdcchan-tick *cy18-chan* cycles)
  (dev.storage.cdc6681:cdc6681-tick *cy18-6681* cycles)
  (dev.io.cdccon:cdccon-tick *cy18-con* cycles)
  (dev.io.ttysimh:ttysimh-tick *cy18-tty* cycles)
  nil)

(defun cy18-simh-irq-p ()
  "1 if any wired A/Q OpenSIMH CDC peripheral asserts an interrupt, else 0."
  (if (or (/= (dev.bus.cdcchan:cdcchan-irq-p *cy18-chan*) 0)
          (/= (dev.storage.cdc6681:cdc6681-irq-p *cy18-6681*) 0)
          (/= (dev.io.cdccon:cdccon-irq-p *cy18-con*) 0)
          (/= (dev.io.ttysimh:ttysimh-irq-p *cy18-tty*) 0))
      1
      0))

(defun cy18-simh-out (equip q a)
  "Handle A/Q channel OUT for equipment EQUIP (2=cdcchan, 3=cdc6681, 4=cdccon, 5=ttysimh)."
  (declare (type u32 equip q a))
  (let ((off (logand (ash (logand q #x0F) 2) #x3C)))
    (declare (type u32 off))
    (case equip
      (2 (dev.bus.cdcchan:cdcchan-write *cy18-chan* off a))
      (3 (dev.storage.cdc6681:cdc6681-write *cy18-6681* off a))
      (4 (dev.io.cdccon:cdccon-write *cy18-con* off a))
      (5 (dev.io.ttysimh:ttysimh-write *cy18-tty* off a))
      (otherwise nil)))
  (the (unsigned-byte 32) 0))

(defun cy18-simh-in (equip q)
  "Handle A/Q channel INP for equipment EQUIP (2=cdcchan, 3=cdc6681, 4=cdccon, 5=ttysimh)."
  (declare (type u32 equip q))
  (let ((off (logand (ash (logand q #x0F) 2) #x3C)))
    (declare (type u32 off))
    (the (unsigned-byte 32)
         (logand (case equip
                   (2 (dev.bus.cdcchan:cdcchan-read *cy18-chan* off))
                   (3 (dev.storage.cdc6681:cdc6681-read *cy18-6681* off))
                   (4 (dev.io.cdccon:cdccon-read *cy18-con* off))
                   (5 (dev.io.ttysimh:ttysimh-read *cy18-tty* off))
                   (otherwise 0))
                 #xFFFF))))
