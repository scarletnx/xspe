;;;; sched.lisp - WonderSwan 3.072 MHz clock constants, backing windows, and global state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wswan)

;; NEC V30MZ runs at 3.072 MHz; 256 cycles/line * 159 lines = 40704 cycles/frame (~75.47 Hz) [MAME]
(defconstant +cpu-hz+ 3072000)
(defconstant +ws-w+ 224)
(defconstant +ws-h+ 144)
(defconstant +cycles-per-line+ 256)
(defconstant +lines-per-frame+ 159)

;; Backing windows in core flat memory
(defconstant +iram+     #x00000000)     ; 64 KiB internal RAM (16 KiB active on mono WS)
(defconstant +ieeprom+  #x00010000)     ; 2 KiB internal EEPROM (1 KiB active on mono WS)
(defconstant +ceeprom+  #x00011000)     ; 2 KiB cartridge EEPROM
(defconstant +sram+     #x00020000)     ; up to 512 KiB cartridge SRAM
(defconstant +sram-max+ #x00080000)
(defconstant +screen+   #x000C0000)     ; 224x144 xRGB8888 output framebuffer (128 KiB)
(defconstant +rom+      #x00100000)     ; Cartridge ROM (up to 16 MiB)
(defconstant +rom-max+  #x01000000)

(declaim (type i386 *cpu*))
(defvar *cpu* (make-i386))

(declaim (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *rom-size* *sram-size*)
         (type u16 *line-cyc*)
         (type u8 *scanline* *ws-stop* *frame-done* *ws-vertical* *rom-color* *rom-has-rtc*))

(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *rom-size* 0)
(defparameter *sram-size* 0)
(defparameter *line-cyc* 0)
(defparameter *scanline* 0)
(defparameter *ws-stop* 0)
(defparameter *frame-done* 0)
(defparameter *ws-vertical* 0)          ; 0 = horizontal 224x144, 1 = vertical 144x224
(defparameter *rom-color* 0)
(defparameter *rom-has-rtc* 0)

(defun wswan-clock-usec ()
  (floor (* *cycles* 1000000) +cpu-hz+))
