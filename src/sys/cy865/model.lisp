;;;; model.lisp - the Cyber 170-865 (170 state) as a model of src/sys/cyber: twenty PPs, cyber865 CP, up to 512K CM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Twenty peripheral processors (pp170), the 800-series 170-state central
;;;; processor (src/isa/cdc60 cyber865: 21-bit RA/FL, f175 floating point,
;;;; microsecond clock 016, no central memory wrap), 679 tape controller,
;;;; 865 Status and Control Register model/memory bits on channels 16/36
;;;; (+SCR+ = 2), and the 800-series maintenance channel on channel 17.

(in-package :sys.cyber)

(defconstant +pp-count+ 20)
(defconstant +cm-words-max+ #o2000000)
(defconstant +cm-words-default+ #o1000000)
(defconstant +cp-per-round+ 10)
(defconstant +chan-console+ #o10)
(defconstant +chan-tape+ #o13)
(defconstant +chan-disk+ #o11)
(defconstant +chan-clock+ #o14)
(defconstant +mt-ctl+ 679 "the 679 tape controller on channel 13")
(defconstant +scr+ 2 "865 status and control register (ch 16/36, model/memory bits) + maintenance channel (ch 17)")

(defmacro pp-step (p) `(isa.cdc12::pp170-step ,p))
(defmacro cp-step (c) `(isa.cdc60::cyber865-step ,c))
