;;;; sched.lisp - MIPS Boards CPU state, flat memory regions, and clock counters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.malta)

(defconstant +stop-none+  0)
(defconstant +stop-halt+  1)
(defconstant +stop-fault+ 2)

;; Guest flat-memory backing (all below staging #x60000000)
(defconstant +ram-max+  #x08000000)      ; up to 128 MiB DRAM at PA 0
(defconstant +rom-mem+  #x09000000)      ; up to 4 MiB flash/BIOS ROM backing
(defconstant +rom-max+  #x00400000)
(defconstant +vram-mem+ #x0A000000)      ; 16 MiB PCI VGA framebuffer backing

(declaim (type mips *cpu*) (type vga *vga*))
(defvar *cpu* (make-mips))
(defvar *vga* (make-vga))

(declaim (type u64 *ticks* *insns* *frames* *unmapped* *hash-every*)
         (type u32 *ram-size* *rom-size* *entry*)
         (type u8 *stop-why*))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *unmapped* 0)
(defparameter *hash-every* 0)
(defparameter *ram-size* #x08000000)
(defparameter *rom-size* 0)
(defparameter *entry* #xBFC00000)
(defparameter *stop-why* +stop-none+)

(defun malta-clock-usec ()
  (with-machine-model (mipsbrd)
    (let ((hz (model-value :cpu-hz)))
      (declare (type u64 hz))
      (floor (* *ticks* 1000000) hz))))

(defun malta-size ()
  (let ((s (vga-size *vga*)))
    (declare (type u32 s))
    (if (= s 0) (+ 640 (* 65536 480)) s)))
