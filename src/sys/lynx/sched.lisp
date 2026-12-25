;;;; sched.lisp - Atari Lynx 4 MHz clock constants, backing windows, and global state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.lynx)

;; 16 MHz master clock / 4 = 4.0 MHz 65SC02; ~60 Hz LCD refresh (66667 CPU cycles/frame) [MAME lynx.cpp]
(defconstant +cpu-hz+ 4000000)
(defconstant +screen-w+ 160)
(defconstant +screen-h+ 102)
(defconstant +frame-cycles+ 66667)

;; Backing windows in core flat memory
(defconstant +ram+      #x00000000)     ; 64 KiB main RAM (0000h-FFFFh)
(defconstant +bootrom+  #x00010000)     ; 512 B internal Boot ROM (FE00h-FFFFh)
(defconstant +screen+   #x00020000)     ; 160x102 xRGB8888 output framebuffer (64 KiB)
(defconstant +cart0+    #x00100000)     ; Cartridge Bank 0 (up to 1 MiB)
(defconstant +cart1+    #x00200000)     ; Cartridge Bank 1 (up to 1 MiB)
(defconstant +cart-max+ #x00100000)

(declaim (type m6502 *cpu*))
(defvar *cpu* (make-m6502))

(declaim (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *frame-cyc* *cart0-size* *cart1-size* *cart0-page* *cart1-page*)
         (type u16 *bll-entry*)
         (type u8 *lynx-stop* *frame-done* *mapctl* *bootrom-loaded* *bll-loaded* *cart-rot*))

(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *frame-cyc* 0)
(defparameter *cart0-size* 0)
(defparameter *cart1-size* 0)
(defparameter *cart0-page* 1024)
(defparameter *cart1-page* 0)
(defparameter *bll-entry* #x0200)
(defparameter *lynx-stop* 0)
(defparameter *frame-done* 0)
(defparameter *mapctl* 0)
(defparameter *bootrom-loaded* 0)
(defparameter *bll-loaded* 0)
(defparameter *cart-rot* 0)

(defun lynx-clock-usec ()
  (floor *cycles* 4))
