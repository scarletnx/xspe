;;;; sched.lisp - Atari XEGS NTSC/PAL timing and flat guest memory layout.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.xegs)

(defconstant +screen-w+ 320)
(defconstant +screen-h+ 192)
(defconstant +cycles-per-line+ 114)

;; Flat guest memory regions:
;;   00000h..0FFFFh  64 KiB Main RAM (underlying OS/BASIC/Missile Command/Self-Test)
;;   10000h..17FFFh  32 KiB System ROM (0000h-1FFFh Missile Command, 2000h-3FFFh BASIC, 4000h-7FFFh OS/Self-Test)
;;   20000h..3FFFFh  Up to 128 KiB XEGS Cartridge ROM (8K/16K/32K/64K/128K)
(defconstant +ram+      #x00000)
(defconstant +sys-rom+  #x10000)
(defconstant +cart-rom+ #x20000)

(declaim (type m6502 *cpu*)
         (type pia *pia*)
         (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *scanline* *line-cycles* *sysrom-size* *cart-size*)
         (type u16 *entry-addr*)
         (type u8 *xegs-stop* *frame-done* *wsync* *nmi-pulse* *keyboard-attached*))

(defparameter *cpu* (make-m6502))
(defparameter *pia* (make-pia))
(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *scanline* 0)
(defparameter *line-cycles* 0)
(defparameter *sysrom-size* 0)
(defparameter *cart-size* 0)
(defparameter *entry-addr* #x2000)
(defparameter *xegs-stop* 0)
(defparameter *frame-done* 0)
(defparameter *wsync* 0)
(defparameter *nmi-pulse* 0)
(defparameter *keyboard-attached* 0) ; 0=detached (TRIG2=1, boots Missile Command), 1=attached (TRIG2=0)

(defun xegs-pal-p ()
  (machine-feature-case xegshw
    (:pal 1)
    (t 0)))

(defun xegs-cpu-hz ()
  (machine-model-value xegshw :cpu-hz))

(defun xegs-lines-per-frame ()
  (machine-model-value xegshw :lines-per-frame))

(defun xegs-pal-reg ()
  (machine-model-value xegshw :pal-reg))

(defun xegs-clock-usec ()
  (floor (* *cycles* 1000000) (xegs-cpu-hz)))
