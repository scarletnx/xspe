;;;; simhdev.lisp - OpenSIMH CDC/Cyber peripherals wired into src/sys/cyber.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wires the shared OpenSIMH CDC peripheral devices into the CDC 6000 / Cyber 170
;;;; mainframe (cdc6600, cy175, cy865):
;;;;   * dev.bus.cdcchan     : 12-bit PPU channel controller (channels 00..37 octal)
;;;;   * dev.storage.cdc6681 : CDC 6681/7154 disk & 607/669/679 tape controller
;;;;   * dev.io.cdccon       : DD60/6602/6612 console, 405 card reader, 415 punch, 512 printer
;;;;   * dev.io.ttysimh      : SIMH console/operator TTY serial link

(in-package :sys.cyber)

(defconstant +simh-chan-ur+ #o12)       ; channel 12 octal: card reader, punch, line printer
(defconstant +simh-chan-tty+ #o15)      ; channel 15 octal: operator TTY serial link

(declaim (type dev.bus.cdcchan:cdcchan *cyber-cdcchan*)
         (type dev.storage.cdc6681:cdc6681 *cyber-6681*)
         (type dev.io.cdccon:cdccon *cyber-cdccon*)
         (type dev.io.ttysimh:ttysimh *cyber-tty*))

(defvar *cyber-cdcchan* (dev.bus.cdcchan:make-cdcchan))
(defvar *cyber-6681* (dev.storage.cdc6681:make-cdc6681))
(defvar *cyber-cdccon* (dev.io.cdccon:make-cdccon))
(defvar *cyber-tty* (dev.io.ttysimh:make-ttysimh))

(defun cyber-simh-reset ()
  "Reset the shared OpenSIMH CDC channel, 6681 disk/tape, DD60/unit-record, and TTY devices."
  (dev.bus.cdcchan:cdcchan-reset *cyber-cdcchan*)
  (dotimes (ch 32)
    (dev.bus.cdcchan:cdcchan-set-width *cyber-cdcchan* ch dev.bus.cdcchan:+cdcchan-w12+))
  (dev.bus.cdcchan:cdcchan-set-equip *cyber-cdcchan* +chan-console+ 2)
  (dev.bus.cdcchan:cdcchan-set-equip *cyber-cdcchan* +chan-disk+ 5)
  (dev.bus.cdcchan:cdcchan-set-equip *cyber-cdcchan* +simh-chan-ur+ 6)
  (dev.bus.cdcchan:cdcchan-set-equip *cyber-cdcchan* +chan-tape+ 3)
  (dev.bus.cdcchan:cdcchan-set-equip *cyber-cdcchan* +simh-chan-tty+ 7)
  (dev.storage.cdc6681:cdc6681-reset *cyber-6681*)
  (dev.io.cdccon:cdccon-reset *cyber-cdccon*)
  (dev.io.ttysimh:ttysimh-reset *cyber-tty*)
  nil)

(defun cyber-simh-tick (cycles)
  "Advance OpenSIMH CDC peripherals by CYCLES."
  (declare (type u32 cycles))
  (dev.bus.cdcchan:cdcchan-tick *cyber-cdcchan* cycles)
  (dev.storage.cdc6681:cdc6681-tick *cyber-6681* cycles)
  (dev.io.cdccon:cdccon-tick *cyber-cdccon* cycles)
  (dev.io.ttysimh:ttysimh-tick *cyber-tty* cycles)
  nil)

(defun cyber-simh-irq-p ()
  "1 if any wired OpenSIMH CDC peripheral asserts an interrupt, else 0."
  (if (or (/= (dev.bus.cdcchan:cdcchan-irq-p *cyber-cdcchan*) 0)
          (/= (dev.storage.cdc6681:cdc6681-irq-p *cyber-6681*) 0)
          (/= (dev.io.cdccon:cdccon-irq-p *cyber-cdccon*) 0)
          (/= (dev.io.ttysimh:ttysimh-irq-p *cyber-tty*) 0))
      1
      0))

(defun cyber-simh-func (ch code)
  "Dispatch a 12-bit channel function CODE on channel CH to the wired OpenSIMH CDC devices."
  (declare (type u32 ch code))
  (dev.bus.cdcchan:cdcchan-fan *cyber-cdcchan* ch code)
  (cond
    ((or (= ch +chan-disk+) (= ch +chan-tape+))
     (dev.storage.cdc6681:cdc6681-write *cyber-6681* #x00
       (if (= ch +chan-tape+)
           dev.storage.cdc6681:+cdc6681-mode-tape+
           dev.storage.cdc6681:+cdc6681-mode-disk+))
     (dev.storage.cdc6681:cdc6681-func *cyber-6681* code))
    ((or (= ch +chan-console+) (= ch +simh-chan-ur+))
     (dev.io.cdccon:cdccon-func *cyber-cdccon* code))
    ((= ch +simh-chan-tty+)
     (dev.io.ttysimh:ttysimh-write *cyber-tty* 0 (logand code #xFF))))
  nil)

(defun cyber-simh-in12 (ch)
  "Read one 12-bit input word from the wired OpenSIMH CDC peripheral on channel CH."
  (declare (type u32 ch))
  (let ((w (cond
             ((or (= ch +chan-disk+) (= ch +chan-tape+))
              (dev.storage.cdc6681:cdc6681-in12 *cyber-6681*))
             ((or (= ch +chan-console+) (= ch +simh-chan-ur+))
              (dev.io.cdccon:cdccon-in12 *cyber-cdccon*))
             ((= ch +simh-chan-tty+)
              (logand (dev.io.ttysimh:ttysimh-read *cyber-tty* 0) #xFFF))
             (t (wrap 32 (dev.bus.cdcchan:cdcchan-ian *cyber-cdcchan* ch))))))
    (declare (type u32 w))
    (dev.bus.cdcchan:cdcchan-dev-put *cyber-cdcchan* ch w)
    (logand w #xFFF)))

(defun cyber-simh-out12 (ch w)
  "Write one 12-bit output word W to the wired OpenSIMH CDC peripheral on channel CH."
  (declare (type u32 ch w))
  (let ((v (logand w #xFFF)))
    (declare (type u32 v))
    (dev.bus.cdcchan:cdcchan-oan *cyber-cdcchan* ch v)
    (cond
      ((or (= ch +chan-disk+) (= ch +chan-tape+))
       (dev.storage.cdc6681:cdc6681-out12 *cyber-6681* v))
      ((or (= ch +chan-console+) (= ch +simh-chan-ur+))
       (dev.io.cdccon:cdccon-out12 *cyber-cdccon* v))
      ((= ch +simh-chan-tty+)
       (dev.io.ttysimh:ttysimh-write *cyber-tty* 4 (logand v #xFF)))))
  nil)

(defun cyber-simh-read (slot off)
  "Register read on OpenSIMH peripheral SLOT (0=cdcchan, 1=cdc6681, 2=cdccon, 3=ttysimh) at OFF."
  (declare (type u32 slot off))
  (case slot
    (0 (dev.bus.cdcchan:cdcchan-read *cyber-cdcchan* off))
    (1 (dev.storage.cdc6681:cdc6681-read *cyber-6681* off))
    (2 (dev.io.cdccon:cdccon-read *cyber-cdccon* off))
    (3 (dev.io.ttysimh:ttysimh-read *cyber-tty* off))
    (otherwise 0)))

(defun cyber-simh-write (slot off v)
  "Register write on OpenSIMH peripheral SLOT (0=cdcchan, 1=cdc6681, 2=cdccon, 3=ttysimh) at OFF."
  (declare (type u32 slot off v))
  (case slot
    (0 (dev.bus.cdcchan:cdcchan-write *cyber-cdcchan* off v))
    (1 (dev.storage.cdc6681:cdc6681-write *cyber-6681* off v))
    (2 (dev.io.cdccon:cdccon-write *cyber-cdccon* off v))
    (3 (dev.io.ttysimh:ttysimh-write *cyber-tty* off v))
    (otherwise nil))
  nil)
