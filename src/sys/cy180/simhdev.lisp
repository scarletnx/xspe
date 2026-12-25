;;;; simhdev.lisp - OpenSIMH CDC peripherals mapped in Cyber 180 Segment 15 I/O space.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Segment 15 MMIO windows above the built-in console registers (#x000..#x0FF):
;;;;   #x100..#x13F : dev.bus.cdcchan     (12-bit PPU / Cyber 180 I/O channels)
;;;;   #x200..#x23F : dev.storage.cdc6681 (6681/7154 disk & 669/679 tape controller)
;;;;   #x300..#x33F : dev.io.cdccon       (DD60/6602 console, card reader/punch, printer)
;;;;   #x400..#x43F : dev.io.ttysimh      (SIMH operator TTY)

(in-package :sys.cy180)

(declaim (type dev.bus.cdcchan:cdcchan *cy180-chan*)
         (type dev.storage.cdc6681:cdc6681 *cy180-6681*)
         (type dev.io.cdccon:cdccon *cy180-con*)
         (type dev.io.ttysimh:ttysimh *cy180-tty*))

(defvar *cy180-chan* (dev.bus.cdcchan:make-cdcchan))
(defvar *cy180-6681* (dev.storage.cdc6681:make-cdc6681))
(defvar *cy180-con* (dev.io.cdccon:make-cdccon))
(defvar *cy180-tty* (dev.io.ttysimh:make-ttysimh))

(defun cy180-simh-reset ()
  "Reset Segment 15 OpenSIMH CDC channel, 6681, console/unit-record, and TTY controllers."
  (dev.bus.cdcchan:cdcchan-reset *cy180-chan*)
  (dev.storage.cdc6681:cdc6681-reset *cy180-6681*)
  (dev.io.cdccon:cdccon-reset *cy180-con*)
  (dev.io.ttysimh:ttysimh-reset *cy180-tty*)
  nil)

(defun cy180-simh-tick (cycles)
  "Advance wired OpenSIMH CDC peripherals by CYCLES."
  (declare (type u32 cycles))
  (dev.bus.cdcchan:cdcchan-tick *cy180-chan* cycles)
  (dev.storage.cdc6681:cdc6681-tick *cy180-6681* cycles)
  (dev.io.cdccon:cdccon-tick *cy180-con* cycles)
  (dev.io.ttysimh:ttysimh-tick *cy180-tty* cycles)
  nil)

(defun cy180-simh-irq-p ()
  "1 if any wired Segment 15 OpenSIMH CDC peripheral asserts an interrupt, else 0."
  (if (or (/= (dev.bus.cdcchan:cdcchan-irq-p *cy180-chan*) 0)
          (/= (dev.storage.cdc6681:cdc6681-irq-p *cy180-6681*) 0)
          (/= (dev.io.cdccon:cdccon-irq-p *cy180-con*) 0)
          (/= (dev.io.ttysimh:ttysimh-irq-p *cy180-tty*) 0))
      1
      0))

(defun cy180-simh-read (off)
  "Read 32-bit OpenSIMH CDC peripheral register at Segment 15 byte offset OFF."
  (declare (type u32 off))
  (cond
    ((and (>= off #x100) (< off #x140)) (dev.bus.cdcchan:cdcchan-read *cy180-chan* (- off #x100)))
    ((and (>= off #x200) (< off #x240)) (dev.storage.cdc6681:cdc6681-read *cy180-6681* (- off #x200)))
    ((and (>= off #x300) (< off #x340)) (dev.io.cdccon:cdccon-read *cy180-con* (- off #x300)))
    ((and (>= off #x400) (< off #x440)) (dev.io.ttysimh:ttysimh-read *cy180-tty* (- off #x400)))
    (t 0)))

(defun cy180-simh-write (off val)
  "Write 32-bit OpenSIMH CDC peripheral register at Segment 15 byte offset OFF."
  (declare (type u32 off val))
  (cond
    ((and (>= off #x100) (< off #x140)) (dev.bus.cdcchan:cdcchan-write *cy180-chan* (- off #x100) val))
    ((and (>= off #x200) (< off #x240)) (dev.storage.cdc6681:cdc6681-write *cy180-6681* (- off #x200) val))
    ((and (>= off #x300) (< off #x340)) (dev.io.cdccon:cdccon-write *cy180-con* (- off #x300) val))
    ((and (>= off #x400) (< off #x440)) (dev.io.ttysimh:ttysimh-write *cy180-tty* (- off #x400) val))
    (t nil))
  nil)
