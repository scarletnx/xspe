;;;; sched.lisp - Atari 5200 NTSC timing (1.7897725 MHz) and flat guest memory layout.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.a5200)

(defconstant +cpu-hz+ 1789773)
(defconstant +screen-w+ 320)
(defconstant +screen-h+ 192)
(defconstant +cycles-per-line+ 114)
(defconstant +lines-per-frame+ 262)

;; Flat guest memory regions:
;;   00000h..03FFFh  16 KiB Main RAM (0000h..3FFFh)
;;   08000h..087FFh  2 KiB BIOS ROM (F800h..FFFFh)
;;   10000h..19FFFh  Up to 40 KiB Cartridge ROM (4000h..BFFFh / BBSB banks)
(defconstant +ram+      #x00000)
(defconstant +bios-rom+ #x08000)
(defconstant +cart-rom+ #x10000)

(declaim (type m6502 *cpu*)
         (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *scanline* *line-cycles* *bios-size* *cart-size*)
         (type u8 *a52-stop* *frame-done* *wsync* *nmi-pulse*))

(defparameter *cpu* (make-m6502))
(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *scanline* 0)
(defparameter *line-cycles* 0)
(defparameter *bios-size* 0)
(defparameter *cart-size* 0)
(defparameter *a52-stop* 0)
(defparameter *frame-done* 0)
(defparameter *wsync* 0)
(defparameter *nmi-pulse* 0)

(defun a52-ports ()
  "controller port count from active a5200hw model (4 or 2)"
  (machine-model-value a5200hw :ports))

(defun a52-clock-usec ()
  "virtual microseconds from 1.789773 MHz SALLY 6502C cycles"
  (floor (* *cycles* 1000000) +cpu-hz+))
