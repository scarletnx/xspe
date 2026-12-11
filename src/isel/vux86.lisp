;;;; vux86.lisp - the PS2 vector units' upper (FMAC) instructions -> x86-64, a client of the generic front (front.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; VF and ACC are 128-bit registers (src/isa/vu/state.lisp), an FMAC operation a map of their lanes
;;;; (src/isa/vu/micro.lisp's VU-FMAC), its arithmetic the EE's (src/isa/mips/eefloat.lisp's macros):
;;;; the front reads it as the SPU's (spux86.lisp), and the cover takes it to x86-64's vector forms.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(vu-x86-search vu-x86-tilings vu-x86-tilings-of verify-vu-x86 prove-vu-variant print-vu-x86
            print-vu-x86-proofs))

  (defvar *vu-x86-tilings* nil
    "the plans VU1's blocks take (VU-X86-TILINGS), kept by recplans.lisp")

  (defparameter *vu-x86-rec-names* (list 'isa.vu::mul 'isa.vu::mulq 'isa.vu::muli 'isa.vu::mula)
    "the uppers whose plans VU1's blocks take (src/rec/ps2x86.lisp): those isel_vux86 checks and proves")

  (defun vu-x86-search (&optional names (strategy :cover))
    "VU-UPPER -> x86-64 variants via the generic DEFINSN front (GUEST-SEARCH)"
    (guest-search 'isa.vu::vu-upper (isel-host :x86) :names names :strategy strategy))

  (defun vu-x86-tilings-of (names)
    "the plans of NAMES, through the build's search cache (PAIR-SEARCH): a test that runs again on the
     same inputs reads them back instead of searching again"
    (pair-search (format nil "VU-UPPER -> x86-64:~{ ~(~A~)~}" names) (lambda () (vu-x86-search names))))

  (defun vu-x86-tilings ()
    "the plans of *VU-X86-REC-NAMES*, through the build's search cache (PAIR-SEARCH)"
    (or *vu-x86-tilings* (vu-x86-tilings-of *vu-x86-rec-names*)))

  (defun verify-vu-x86 (name variant samples)
    (verify-guest-variant 'isa.vu::vu-upper (isel-host :x86) name variant samples))

  (defun prove-vu-variant (name variant)
    (prove-guest-variant 'isa.vu::vu-upper (isel-host :x86) name variant))

  (defun print-vu-x86 (names &optional (samples 0))
    (print-guest-tilings 'isa.vu::vu-upper (isel-host :x86) (vu-x86-tilings-of names) :samples samples))

  (defun print-vu-x86-proofs (names)
    (print-guest-proofs "vu-upper -> x86-64" 'isa.vu::vu-upper (isel-host :x86) (vu-x86-tilings-of names))))
