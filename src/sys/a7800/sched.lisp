;;;; sched.lisp - Atari 7800 master-clock timing (7.16/7.09 MHz) and flat guest memory layout.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SALLY 6502C runs at 1.79 MHz (4 master clocks) for MARIA/RAM/Cart/BIOS accesses
;;;; and stretches to 1.19 MHz (6 master clocks) for TIA (0000h-001Fh) and RIOT
;;;; (0280h-02FFh) accesses. One scanline is 454 master clocks [A7800-SG] [MAME].

(in-package :sys.a7800)

(defconstant +screen-w+ 320)
(defconstant +screen-h+ 240)
(defconstant +mcycles-per-line+ 454)

;; Flat guest memory regions:
;;   00000h..00FFFh  4 KiB Main RAM (1800h..27FFh; 2040h-20FFh & 2140h-21FFh mirror ZP/Stack)
;;   04000h..07FFFh  16 KiB BIOS ROM (F000h..FFFFh for 4K NTSC, C000h..FFFFh for 16K PAL)
;;   10000h..17FFFh  Up to 32 KiB Cartridge SuperRAM / Banked RAM (4000h..7FFFh)
;;   20000h..9FFFFh  Up to 512 KiB Cartridge ROM (.a78 / raw)
(defconstant +ram+      #x00000)
(defconstant +bios-rom+ #x04000)
(defconstant +cart-ram+ #x10000)
(defconstant +cart-rom+ #x20000)

(declaim (type m6502 *cpu*)
         (type u64 *master-cycles* *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *scanline* *line-mcycles* *riot-mcyc-acc* *bios-size* *cart-size*)
         (type u8 *a78-stop* *frame-done* *nmi-pulse* *compat-warned*))

(defparameter *cpu* (make-m6502))
(defparameter *master-cycles* 0)
(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *scanline* 0)
(defparameter *line-mcycles* 0)
(defparameter *riot-mcyc-acc* 0)
(defparameter *bios-size* 0)
(defparameter *cart-size* 0)
(defparameter *a78-stop* 0)
(defparameter *frame-done* 0)
(defparameter *nmi-pulse* 0)
(defparameter *compat-warned* 0)

(defun a78-pal-p ()
  (machine-feature-case a7800hw
    (:pal 1)
    (t 0)))

(defun a78-master-hz ()
  (machine-model-value a7800hw :master-hz))

(defun a78-lines-per-frame ()
  (machine-model-value a7800hw :lines-per-frame))

(defun a78-vblank-end ()
  (machine-model-value a7800hw :vblank-end))

(defun a78-vblank-start ()
  (machine-model-value a7800hw :vblank-start))

(defun a78-clock-usec ()
  "virtual microseconds from 7.16 / 7.09 MHz master clock"
  (floor (* *master-cycles* 1000000) (a78-master-hz)))
