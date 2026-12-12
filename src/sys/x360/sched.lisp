;;;; sched.lisp - Xenon 6-thread state, 3.2 GHz clock, 49.875 MHz timebase and 60 Hz VSync.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.x360)

(defconstant +cpu-hz+ 3200000000)       ; 3.2 GHz Xenon core clock ([FREE60], [XENIA])
(defconstant +tb-hz+ 49875000)          ; 49.875 MHz timebase
(defconstant +tb-ratio+ 64)             ; 3200000000 / 49875000 ~= 64
(defconstant +frame-cycles+ 53333333)   ; 60 Hz display frame (3.2 GHz / 60)

;; Three Xenon cores, two SMT hardware threads per core (0..5); title main runs on thread 0.
(declaim (type ppu *thr0* *thr1* *thr2* *thr3* *thr4* *thr5*)
         (type u8 *hw-thread* *x360-stop* *frame-done* *last-exc*)
         (type u32 *cpi* *exit-code* *last-exc-pc*)
         (type u64 *insns* *frames* *frame-limit* *insn-limit*))
(defvar *thr0* (make-ppu))
(defvar *thr1* (make-ppu))
(defvar *thr2* (make-ppu))
(defvar *thr3* (make-ppu))
(defvar *thr4* (make-ppu))
(defvar *thr5* (make-ppu))
(defparameter *hw-thread* 0)
(defparameter *cpi* 1)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)          ; 0: unlimited
(defparameter *insn-limit* 0)           ; 0: unlimited
(defparameter *x360-stop* 0)            ; 0: running; 1: limit; 2: guest exit; 3: fault
(defparameter *frame-done* 0)           ; 1: a frame ended (vsync-event or VdSwap)
(defparameter *exit-code* 0)
(defparameter *last-exc* 0)
(defparameter *last-exc-pc* 0)

(defun cur-cpu ()
  "Return the active Xenon hardware thread's PPU struct."
  (case *hw-thread*
    (1 *thr1*)
    (2 *thr2*)
    (3 *thr3*)
    (4 *thr4*)
    (5 *thr5*)
    (t *thr0*)))

(defun x360-select-thread (id)
  "Select active Xenon hardware thread 0..5."
  (declare (type u8 id))
  (setq *hw-thread* (if (< id 6) id 0))
  nil)

(defun x360-clock-usec ()
  "Virtual elapsed microseconds from Xenon core cycles."
  (floor (* *now* 1000000) +cpu-hz+))

;;; ---- events --------------------------------------------------------------------------------

(defconstant ev-vsync 0)
(define-event-slots ev-count 1 run-event)

;; Machine timebase hook (redefines ISA.PPC:PPU-TIMEBASE)
(defun ppu-timebase ()
  (floor *now* +tb-ratio+))
