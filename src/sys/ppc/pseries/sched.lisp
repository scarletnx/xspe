;;;; sched.lisp - PowerPC pSeries / PowerNV CPU state, memory bounds, and clock counters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pseries)

(defconstant +stop-none+   0)
(defconstant +stop-halt+   1)
(defconstant +stop-fault+  2)
(defconstant +stop-reboot+ 3)

;; Flat guest memory regions (all below staging #x60000000)
(defconstant +ram-max+  #x10000000)      ; up to 256 MiB guest RAM at PA 0
(defconstant +rom-base+ #x10000000)      ; up to 16 MiB firmware / PNOR image backing
(defconstant +rom-max+  #x01000000)
(defconstant +cpu-hz+   2000000000)      ; 2 GHz nominal core frequency

(declaim (type ppu *cpu*))
(defvar *cpu* (make-ppu))

(declaim (type u64 *ticks* *insns* *slices* *entry* *unmapped* *hcalls* *rtas-calls* *xscom-ops*)
         (type u32 *ram-size* *rom-size*)
         (type u8 *stop-why*))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *slices* 0)
(defparameter *entry* #x00000100)
(defparameter *unmapped* 0)
(defparameter *hcalls* 0)
(defparameter *rtas-calls* 0)
(defparameter *xscom-ops* 0)
(defparameter *ram-size* #x10000000)
(defparameter *rom-size* 0)
(defparameter *stop-why* +stop-none+)

(defun pseries-clock-usec ()
  "Virtual time in microseconds from executed instructions."
  (floor (* *ticks* 1000000) +cpu-hz+))

(defun ppu-timebase ()
  "Architected PowerPC timebase ticking at model :tb-hz from *TICKS*."
  (with-machine-model (pseries)
    (let ((tb-hz (model-value :tb-hz)))
      (declare (type u64 tb-hz))
      (floor (* *ticks* (floor tb-hz 1000000)) (floor +cpu-hz+ 1000000)))))
