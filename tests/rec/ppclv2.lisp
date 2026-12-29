;;;; ppclv2.lisp - what the PPU recompiler (src/rec/ppc.lisp) takes from LV2, for tests/rec/ppccodegone.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after the PPU files and before src/rec, in place of src/sys/ps3/lv2:
;;;; its package, SCHED-STEP (a thread's ordinary PPU instructions up to MAX),
;;;; *SCHED-INSN* and OS-CODE-GONE (code that went), as sched.lisp has them, and
;;;; PAGE-FAULT-CAPTURE-REC with its two arrays, as pgfault.lisp has them.
;;;; The recompiler redefines SCHED-STEP to run blocks, OS-CODE-GONE to drop them, and
;;;; PAGE-FAULT-CAPTURE-REC to read the side table of the blocks' memory accesses.

(defpackage :sys.ps3.lv2
  (:use :cl :core :isa.ppc))

(in-package :sys.ps3.lv2)

(declaim (type (unsigned-byte 32) *sched-insn*))
(defparameter *sched-insn* 0)

(declaim (notinline sched-step))
(defun sched-step (cpu max)
  (declare (type ppu cpu) (type (unsigned-byte 64) max) (ignore max))
  (ppu-step cpu)
  1)

(declaim (notinline os-code-gone))
(defun os-code-gone (a size)
  (declare (type (unsigned-byte 64) a size) (ignorable a size))
  nil)

(declaim (type (simple-array (unsigned-byte 64) (1)) *pf-ctx-pc*) (type (simple-array (unsigned-byte 64) (32)) *pf-ctx-gpr*))
(defparameter *pf-ctx-pc* (make-array 1 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pf-ctx-gpr* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(declaim (notinline page-fault-capture-rec))
(defun page-fault-capture-rec (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
