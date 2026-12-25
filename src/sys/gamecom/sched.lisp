;;;; sched.lisp - Tiger Game.com clock constants, backing memory windows, and global state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gamecom)

;; Sharp SM8521 runs at 11.0592 MHz / 2 = 5.5296 MHz; ~59.7 Hz LCD refresh [MAME gamecom.cpp]
(defconstant +cpu-hz+ 5529600)
(defconstant +screen-w+ 200)
(defconstant +screen-h+ 160)
(defconstant +frame-cycles+ 92623)      ; ~59.7 Hz
(defconstant +line-cycles+ 578)         ; 160 active lines per frame

;; Backing windows in core flat memory
(defconstant +iram+     #x00000000)     ; 1 KiB internal RAM (0000h-03FFh)
(defconstant +wram+     #x00001000)     ; 8 KiB external work RAM (E000h-FFFFh)
(defconstant +vram0+    #x00004000)     ; 16 KiB LCD VRAM bank 0
(defconstant +vram1+    #x00008000)     ; 16 KiB LCD VRAM bank 1
(defconstant +irom+     #x0000C000)     ; 4 KiB internal system ROM (1000h-1FFFh)
(defconstant +screen+   #x00010000)     ; 200x160 xRGB8888 output framebuffer (128 KiB)
(defconstant +slot0+    #x00100000)     ; Cartridge Slot 0 (up to 2 MiB)
(defconstant +slot1+    #x00300000)     ; Cartridge Slot 1 (up to 2 MiB)
(defconstant +cart-max+ #x00200000)     ; 2 MiB per cartridge slot

(declaim (type sm8500 *cpu*))
(defvar *cpu* (make-sm8500))

(declaim (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *frame-cyc* *slot0-size* *slot1-size*)
         (type u8 *gc-stop* *frame-done* *irom-loaded* *active-slot*))

(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *frame-cyc* 0)
(defparameter *slot0-size* 0)
(defparameter *slot1-size* 0)
(defparameter *gc-stop* 0)
(defparameter *frame-done* 0)
(defparameter *irom-loaded* 0)
(defparameter *active-slot* 0)

(defun gamecom-clock-usec ()
  (floor (* *cycles* 1000000) +cpu-hz+))
