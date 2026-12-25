;;;; sched.lisp - PowerPC Mac CPU state, memory backing, and clocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ppcmac)

(defconstant +stop-none+  0)
(defconstant +stop-halt+  1)
(defconstant +stop-fault+ 2)

;; Guest flat-memory layout (all below staging #x60000000)
(defconstant +ram-max+  #x08000000)      ; up to 128 MiB DRAM at PA 0
(defconstant +rom-mem+  #x09000000)      ; 1 MiB OpenBIOS / BootROM backing
(defconstant +rom-max+  #x00100000)
(defconstant +vram-mem+ #x0A000000)      ; 16 MiB PCI VGA framebuffer backing

(declaim (type ppu *cpu*) (type vga *vga*))
(defvar *cpu* (make-ppu))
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
(defparameter *entry* #xFFF00100)
(defparameter *stop-why* +stop-none+)

(defun ppcmac-clock-usec ()
  (with-machine-model (ppcmac)
    (let ((hz (model-value :cpu-hz)))
      (declare (type u64 hz))
      (floor (* *ticks* 1000000) hz))))

(defun ppu-timebase ()
  (with-machine-model (ppcmac)
    (let ((hz (model-value :cpu-hz))
          (tb (model-value :tb-hz)))
      (declare (type u64 hz tb))
      (floor (* *ticks* (floor tb 1000)) (floor hz 1000)))))

(defun ppcmac-size ()
  (let ((s (vga-size *vga*)))
    (declare (type u32 s))
    (if (= s 0) (+ 640 (* 65536 480)) s)))
