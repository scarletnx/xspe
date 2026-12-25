;;;; sched.lisp - SPARC64 sun4u / sun4v / Niagara CPU state, memory regions, and clocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sun4u)

(defconstant +stop-none+  0)
(defconstant +stop-halt+  1)
(defconstant +stop-fault+ 2)

;; Guest flat-memory regions (all below staging #x60000000)
(defconstant +ram-max+  #x08000000)      ; up to 128 MiB DRAM
(defconstant +rom-mem+  #x09000000)      ; up to 4 MiB OpenBIOS / OBP PROM backing
(defconstant +rom-max+  #x00400000)
(defconstant +vram-mem+ #x0A000000)      ; 16 MiB PCI VGA framebuffer backing

(declaim (type sparc *cpu*) (type vga *vga*))
(defvar *cpu* (make-sparc))
(defvar *vga* (make-vga))

(declaim (type u64 *ticks* *insns* *frames* *unmapped* *hv-calls* *entry* *hash-every*)
         (type u32 *ram-size* *rom-size*)
         (type u8 *stop-why*))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *unmapped* 0)
(defparameter *hv-calls* 0)
(defparameter *entry* #x00004000)
(defparameter *hash-every* 0)
(defparameter *ram-size* #x08000000)
(defparameter *rom-size* 0)
(defparameter *stop-why* +stop-none+)

(defun sun4u-clock-usec ()
  (with-machine-model (sun4u)
    (let ((hz (model-value :cpu-hz)))
      (declare (type u64 hz))
      (floor (* *ticks* 1000000) hz))))

(defun sun4u-size ()
  (let ((s (vga-size *vga*)))
    (declare (type u32 s))
    (if (= s 0) (+ 640 (* 65536 480)) s)))
