;;;; start.lisp - the Wii U's start state: what Cafe OS starts Espresso cores and threads with.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One source for Cafe OS boot (loader.lisp, thread.lisp) and instruction selection, which plans mode
;;;; fields of these registers at these values, each plan guarded by them (src/isel/seeds.lisp). Loaded
;;;; first by src/sys/wiiu/files.cmake and passed to ahead-of-time plan search via XSPE_MACHINE_START.

(in-package :core)

(defparameter *start-state* '((:ppu :msr #x0000B000) (:ppu :hid2 #xE0000000))
  "((isa register value) ...), ISA a DEFISA name and REGISTER a single register of its DEFREGS:
   Cafe OS starts Espresso with MSR[EE,FP,ME] (#x0000B000) and HID2[LSQE,WPE,PSE] (#xE0000000) set")

(defun start-state-value (isa register)
  "the value REGISTER of ISA (symbols of any package, compared by name) starts at, from
   *START-STATE*; nil where it names none (the ISA's reset value then)"
  (third (find-if (lambda (e) (and (string= (symbol-name (first e)) (symbol-name isa))
                                   (string= (symbol-name (second e)) (symbol-name register))))
                  *start-state*)))
