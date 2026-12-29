;;;; flatwatch.lisp - the written pages of a machine whose graphics unit reads the flat guest memory
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The machine hooks of the presenter's written-page tokens (PRESENT-WPG-*, common.lisp) by HOST-MEM-WRITTEN
;;;; (memwritten.lisp): the host is asked which pages were written, so what a cache holds is good for as long as no byte
;;;; under it changes, whoever writes. There is one table of generations, the host's, for all who ask. A graphics address is
;;;; a guest address here. A machine whose graphics unit has pages of its own translates them first (src/sys/nx/gpuwb.lisp).
;;;;
;;;; A machine takes it by loading this file after common.lisp and calling PRESENT-FLAT-WATCH-OPEN when its presenter
;;;; opens. Where the host cannot tell, that changes nothing: a copy lives as long as it did.

(in-package :present)

(declaim (type u32 *present-flat-point*))
(defparameter *present-flat-point* 0
  "The place in the command stream from which on nothing that the graphics unit reads may be written before the next place,
   a number other than 0 for each: a page is asked about once at each. 0: the machine names none, so each look asks.")

(defun present-flat-written (address bytes)
  "the generation of guest [ADDRESS, ADDRESS + BYTES), all ones when it cannot be told"
  (declare (type u64 address bytes))
  (if (or (> address #xFFFFFFFF) (> bytes #xFFFFFFFF))
      #xFFFFFFFFFFFFFFFF
      (host-mem-written (wrap 32 address) (wrap 32 bytes) *present-flat-point*)))

(defun present-wpg-arm-guest (address bytes)
  (declare (type u64 address bytes))
  (let ((newest (if (= bytes 0) 1 (present-flat-written address bytes))))
    (declare (type u64 newest))
    (if (= newest #xFFFFFFFFFFFFFFFF) 0 newest)))

(defun present-wpg-guest-written-since-p (address bytes wseen)
  (declare (type u64 address bytes wseen))
  (cond ((= wseen 0) 1)
        ((= bytes 0) 0)
        ((> (present-flat-written address bytes) wseen) 1)
        (t 0)))

(defun present-wpg-hw-clock ()
  ;; never the same twice: that no clock passed says nothing where the host is asked and does not tell by itself
  (host-mem-written-clock))

(defun present-wpg-hw-reset ()
  (host-mem-written-note 0 #xFFFFFFFF)
  nil)

(defun present-wpg-hw-note-write (address bytes)
  (declare (type u64 address bytes))
  (when (and (<= address #xFFFFFFFF) (> bytes 0))
    (host-mem-written-note (wrap 32 address) (wrap 32 (min bytes (- #x100000000 address) #xFFFFFFFF))))
  nil)

(defun present-flat-watch-open ()
  "copies of guest memory live until their pages are written, where the host can tell -> 1, else 0"
  (let ((known (host-mem-written-known)))
    (declare (type u32 known))
    (unless (= known 0) (present-wpg-set-hw 1))
    known))

(defun present-flat-watch-close ()
  (present-wpg-set-hw 0)
  nil)
