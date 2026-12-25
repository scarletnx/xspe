;;;; sched.lisp - Atari 800 NTSC/PAL timing (1.79 / 1.77 MHz) and flat guest memory layout.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.atari800)

(defconstant +cpu-hz+ 1789773)
(defconstant +screen-w+ 320)
(defconstant +screen-h+ 192)
(defconstant +cycles-per-line+ 114)
(defconstant +lines-per-frame+ 262)

;; Flat guest memory regions:
;;   00000h..0FFFFh  64 KiB Addressable RAM (0000h..BFFFh + vectors when no OS ROM)
;;   10000h..127FFh  10 KiB OS ROM (D800h..FFFFh when --os loaded)
;;   14000h..17FFFh  16 KiB Cartridge ROM (8000h..BFFFh when cart loaded)
(defconstant +ram+      #x00000)
(defconstant +os-rom+   #x10000)
(defconstant +cart-rom+ #x14000)

(declaim (type m6502 *cpu*)
         (type pia *pia*)
         (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *scanline* *line-cycles* *os-size* *cart-size*)
         (type u16 *entry-addr*)
         (type u8 *a8-stop* *frame-done* *wsync* *nmi-pulse*))

(defparameter *cpu* (make-m6502))
(defparameter *pia* (make-pia))

(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *scanline* 0)
(defparameter *line-cycles* 0)
(defparameter *os-size* 0)
(defparameter *cart-size* 0)
(defparameter *entry-addr* #x2000)
(defparameter *a8-stop* 0)
(defparameter *frame-done* 0)
(defparameter *wsync* 0)
(defparameter *nmi-pulse* 0)

(defun a8-pal-p ()
  "1 when built/selected as PAL Atari 800, 0 for NTSC"
  (machine-feature-case atari800hw
    (:pal 1)
    (t 0)))

(defun a8-cpu-hz ()
  "CPU clock in Hz from the active Atari 800 hardware model"
  (machine-model-value atari800hw :cpu-hz))

(defun a8-lines-per-frame ()
  "total scanlines per frame: 262 (NTSC) or 312 (PAL)"
  (machine-model-value atari800hw :lines-per-frame))

(defun a8-pal-reg ()
  "GTIA PAL register ($D014): 0Fh on NTSC, 01h on PAL [ATARI-HM] [MAME]"
  (machine-model-value atari800hw :pal-reg))

(defun a8-clock-usec ()
  "virtual microseconds from MOS 6502 / SALLY cycles"
  (floor (* *cycles* 1000000) (a8-cpu-hz)))
