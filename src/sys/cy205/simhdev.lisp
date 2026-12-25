;;;; simhdev.lisp - OpenSIMH CDC peripherals mapped in Cyber 205 Station Processor Channel MMIO.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Virtual page 240 (#xF0000..#xF0FFF) windows above built-in station console (#x000..#x0FF):
;;;;   #x100..#x13F : dev.bus.cdcchan     (12-bit/channel multiplexer)
;;;;   #x200..#x23F : dev.storage.cdc6681 (6681/7154 disk & 669/679 tape controller)
;;;;   #x300..#x33F : dev.io.cdccon       (DD60/6602 console, card reader/punch, printer)
;;;;   #x400..#x43F : dev.io.ttysimh      (SIMH station TTY)

(in-package :sys.cy205)

(declaim (type dev.bus.cdcchan:cdcchan *cy205-chan*)
         (type dev.storage.cdc6681:cdc6681 *cy205-6681*)
         (type dev.io.cdccon:cdccon *cy205-con*)
         (type dev.io.ttysimh:ttysimh *cy205-tty*))

(defvar *cy205-chan* (dev.bus.cdcchan:make-cdcchan))
(defvar *cy205-6681* (dev.storage.cdc6681:make-cdc6681))
(defvar *cy205-con* (dev.io.cdccon:make-cdccon))
(defvar *cy205-tty* (dev.io.ttysimh:make-ttysimh))

(defun cy205-simh-reset ()
  "Reset Station Processor OpenSIMH CDC channel, 6681, console/unit-record, and TTY controllers."
  (dev.bus.cdcchan:cdcchan-reset *cy205-chan*)
  (dev.storage.cdc6681:cdc6681-reset *cy205-6681*)
  (dev.io.cdccon:cdccon-reset *cy205-con*)
  (dev.io.ttysimh:ttysimh-reset *cy205-tty*)
  nil)

(defun cy205-simh-tick (cycles)
  "Advance wired OpenSIMH CDC peripherals by CYCLES."
  (declare (type u32 cycles))
  (dev.bus.cdcchan:cdcchan-tick *cy205-chan* cycles)
  (dev.storage.cdc6681:cdc6681-tick *cy205-6681* cycles)
  (dev.io.cdccon:cdccon-tick *cy205-con* cycles)
  (dev.io.ttysimh:ttysimh-tick *cy205-tty* cycles)
  nil)

(defun cy205-simh-irq-p ()
  "1 if any wired Station Processor OpenSIMH CDC peripheral asserts an interrupt, else 0."
  (if (or (/= (dev.bus.cdcchan:cdcchan-irq-p *cy205-chan*) 0)
          (/= (dev.storage.cdc6681:cdc6681-irq-p *cy205-6681*) 0)
          (/= (dev.io.cdccon:cdccon-irq-p *cy205-con*) 0)
          (/= (dev.io.ttysimh:ttysimh-irq-p *cy205-tty*) 0))
      1
      0))

(defun cy205-simh-read (off)
  "Read 32-bit OpenSIMH CDC peripheral register at station page byte offset OFF."
  (declare (type u32 off))
  (cond
    ((and (>= off #x100) (< off #x140)) (dev.bus.cdcchan:cdcchan-read *cy205-chan* (- off #x100)))
    ((and (>= off #x200) (< off #x240)) (dev.storage.cdc6681:cdc6681-read *cy205-6681* (- off #x200)))
    ((and (>= off #x300) (< off #x340)) (dev.io.cdccon:cdccon-read *cy205-con* (- off #x300)))
    ((and (>= off #x400) (< off #x440)) (dev.io.ttysimh:ttysimh-read *cy205-tty* (- off #x400)))
    (t 0)))

(defun cy205-simh-write (off val)
  "Write 32-bit OpenSIMH CDC peripheral register at station page byte offset OFF."
  (declare (type u32 off val))
  (cond
    ((and (>= off #x100) (< off #x140)) (dev.bus.cdcchan:cdcchan-write *cy205-chan* (- off #x100) val))
    ((and (>= off #x200) (< off #x240)) (dev.storage.cdc6681:cdc6681-write *cy205-6681* (- off #x200) val))
    ((and (>= off #x300) (< off #x340)) (dev.io.cdccon:cdccon-write *cy205-con* (- off #x300) val))
    ((and (>= off #x400) (< off #x440)) (dev.io.ttysimh:ttysimh-write *cy205-tty* (- off #x400) val))
    (t nil))
  nil)
