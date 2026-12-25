;;;; sched.lisp - Philips CD-i clock, memory backing map and event scheduler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cdi)

(defconstant +cpu-hz+      15500000)    ; 15.5 MHz SCC68070 [MAME] *(unverified)*
(defconstant +bus-clocks+  4)           ; nominal 4 cycles per 68k bus access
(defconstant +line-cycles+ 992)         ; ~15.5 MHz / (50 Hz * 312 lines)

;; Guest flat-memory backing layout (below staging #x60000000)
(defconstant +ram-a-base+  #x00000000)  ; 512 KiB Plane A / Channel 1 DRAM
(defconstant +ram-b-base+  #x00200000)  ; 512 KiB Plane B / Channel 2 DRAM
(defconstant +ram-bank-sz+ #x00080000)  ; 512 KiB per MCD212 bank
(defconstant +rom-base+    #x00400000)  ; 512 KiB System ROM backing
(defconstant +rom-max-sz+  #x00080000)
(defconstant +screen-base+ #x02000000)  ; up to 768x560 XRGB8888 framebuffer (~1.72 MiB)
(defconstant +screen-maxw+ 768)
(defconstant +screen-maxh+ 560)
(defconstant +cd-buf-base+ #x03000000)  ; raw CD sector staging buffer (4 KiB)

(declaim (type m68k *cpu*)
         (type u8 *cdi-stop* *frame-done*)
         (type u32 *scanline* *cdi-entry*)
         (type u64 *insns* *frames* *frame-limit* *insn-limit*))
(defvar *cpu* (make-m68k))
(defparameter *cdi-stop* 0)             ; 0: running, 1: limit, 2: fault/refusal
(defparameter *frame-done* 0)
(defparameter *scanline* 0)
(defparameter *cdi-entry* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)

(defun cdi-clock-usec ()
  (with-machine-model (cdi)
    (let ((hz (model-value :cpu-hz)))
      (declare (type u32 hz))
      (floor (* *now* 1000000) hz))))

(defconstant ev-scanline 0)
(define-event-slots ev-count 1 run-event)

(defun cdi-cycles (n)
  (declare (type u32 n))
  (setq *now* (wrap 64 (+ *now* n)))
  (when (>= *now* *next-event*)
    (run-events))
  nil)
