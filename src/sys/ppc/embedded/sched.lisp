;;;; sched.lisp - PowerPC Embedded / PReP CPU state, memory bounds, and clocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ppcemb)

(defconstant +stop-none+  0)
(defconstant +stop-halt+  1)
(defconstant +stop-fault+ 2)

;; Guest flat-memory layout (all below staging #x60000000)
(defconstant +ram-max+ #x08000000)       ; up to 128 MiB DRAM at PA 0
(defconstant +rom-mem+ #x09000000)       ; up to 4 MiB flash / boot ROM backing
(defconstant +rom-max+ #x00400000)

(declaim (type ppu *cpu*))
(defvar *cpu* (make-ppu))

(declaim (type u64 *ticks* *insns* *slices* *unmapped*)
         (type u32 *ram-size* *rom-size* *entry*)
         (type u8 *stop-why*))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *slices* 0)
(defparameter *unmapped* 0)
(defparameter *ram-size* #x08000000)
(defparameter *rom-size* 0)
(defparameter *entry* #x00010000)
(defparameter *stop-why* +stop-none+)

(defun ppcemb-clock-usec ()
  (with-machine-model (ppcemb)
    (let ((hz (model-value :cpu-hz)))
      (declare (type u64 hz))
      (floor (* *ticks* 1000000) hz))))

(defun ppu-timebase ()
  (with-machine-model (ppcemb)
    (let ((hz (model-value :cpu-hz))
          (tb (model-value :tb-hz)))
      (declare (type u64 hz tb))
      (floor (* *ticks* (floor tb 1000)) (floor hz 1000)))))
