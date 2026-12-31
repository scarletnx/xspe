;;;; csky.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/csky.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: csky ck810

(in-package :isa.csky)
(core::mop-solve "csky" :stop (csky-stop cpu) :isas (ck810) :make make-csky-cpu :step ck810-step :word 32 :order :le
  :file (csky-r cpu) :data (12 13 9) :addr (10 11) :more (7 0 1 2 3 4 5 14)
  :units (lambda (isa w) (declare (ignore isa)) (if (= (ldb (byte 2 30) w) 3) (list (ldb (byte 8 16) w) (ldb (byte 8 24) w) (ldb (byte 8 0) w) (ldb (byte 8 8) w)) (list (ldb (byte 8 16) w) (ldb (byte 8 24) w)))))
