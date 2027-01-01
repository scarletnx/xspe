;;;; cbcopt.lisp - ctil's generator of C bitcode as a maker of words for xcc's optimizer (tools/xcc/src/optwords.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One function at a time: OW-BEGIN, an FVAL-OBJECT for each piece of the frame, then, once its words are there
;;;; (cbcgen.lisp), its labels and words with OW-LABEL and OW-WORD; OW-RUN makes them better. An address is opaque to the
;;;; optimizer, and so is a call's function: cbcgen.lisp gives each a number that it reads back (CODE-BETTER).

(in-package :xcc)

(defconstant +words-cap+ (cap-grow "opt-fn" 262144))
(defconstant +labels-cap+ 1048576)
(defconstant +funcs-cap+ 1)

(defstore lw *lw*
  (bad) (tg) (pass) (fi) (no-opt) (nw) (w +words-cap+ (unsigned-byte 64)) (nlab) (lab +labels-cap+)
  (saves +funcs-cap+) (big +funcs-cap+) (ndbg) (dbg-word +funcs-cap+))
(defaccess lw *lw*)
(defmacro lw-ok () `(= (lw bad) 0))
(defmacro lrefuse (&rest parts) (declare (ignore parts)) `(setf (lw bad) 1))
;; cbcaot needs no table of them from here: no code is made before the image is whole
(defun lw-vol-add (i) (declare (type (unsigned-byte 32) i) (ignore i)) 0)
(defun lw-rel-add (i) (declare (type (unsigned-byte 32) i) (ignore i)) 0)
(defun tg-big-endian (i) "the image's bytes are little end first" (declare (type (unsigned-byte 32) i) (ignore i)) 0)
(defun newlab ()
  (setf (lw nlab) (+ (lw nlab) 1))
  (when (>= (lw nlab) +labels-cap+) (setf (lw bad) 1 (lw nlab) 0))
  (lw nlab))
;; the frame's first 16 bytes have r254
(defun ir-frame-base (saves) (declare (type (unsigned-byte 32) saves) (ignore saves)) 16)
(defun ir-frame-off (at) (declare (type (unsigned-byte 32) at)) (+ at 16))
;; functions are put in place as trees (cbcinline.lisp), not as words
(defun opt-inl-pass-inline (n dbg0) (declare (type (unsigned-byte 32) n dbg0) (ignore dbg0)) n)
(defun opt-inl-post-fn (fs n) (declare (type (unsigned-byte 32) fs n) (ignore fs n)) 0)

;;; ---- a function's words, in and out ---------------------------------------------------------------------

(defun ow-big (big) (declare (type (unsigned-byte 32) big)) (setf (lw big 0) big) 0)
(defun ow-begin () (setf (lw bad) 0 (lw nw) 0 (lw pass) 1 (lw fi) 0 (lw ndbg) 0) (opt-fn-begin) 0)
(defun ow-word (v lab flag id)
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) lab flag id))
  (let ((k (lw nw)))
    (declare (type (unsigned-byte 32) k))
    (if (>= k +opt-fn-cap+)
        (setf (lw bad) 1)
        (setf (lw w k) v (opt wflag k) flag (opt br-lab k) lab (opt addr-id k) id (opt is-tgt k) 0 (lw nw) (+ k 1)))
    0))
(defun ow-labels (n)
  "the function has the labels below N"
  (declare (type (unsigned-byte 32) n))
  (if (>= n +labels-cap+) (setf (lw bad) 1) (setf (lw nlab) n))
  0)
(defun ow-label (l at)
  "label L, of this function at word AT or of another (#xFFFFFFFF)"
  (declare (type (unsigned-byte 32) l at))
  (when (/= (lw bad) 0) (return-from ow-label 0))
  (setf (lw lab l) at)
  (when (/= at #xFFFFFFFF)
    (if (>= (opt nflab) +opt-lab-cap+)
        (setf (opt ovf) 1)
        (setf (opt flab (opt nflab)) l (opt flab-pin (opt nflab)) 0 (opt nflab) (+ (opt nflab) 1))))
  0)
(defun ow-run ()
  "the number of the words of the better function; 0: it has more words or labels than there is room for"
  (when (and (= (lw bad) 0) (= (opt ovf) 0)) (opt-fn-end 0))
  (if (and (= (lw bad) 0) (= (opt ovf) 0)) (lw nw) 0))
(defun ow-get (k) (declare (type (unsigned-byte 32) k)) (lw w k))
(defun ow-lab (k) (declare (type (unsigned-byte 32) k)) (opt br-lab k))
(defun ow-flag (k) (declare (type (unsigned-byte 32) k)) (opt wflag k))
(defun ow-at (l) (declare (type (unsigned-byte 32) l)) (lw lab l))
