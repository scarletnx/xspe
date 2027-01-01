;;;; model.lisp - CDC 6000 / Cyber 170 machine model helpers (zero-cost single revision, runtime mux).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Resolves properties and features of family CYBERHW at compile time when a
;;;; single revision is subscribed, or via a compact static-subset CASE over
;;;; MODEL-SELECT-ID when multiple revisions are subscribed (src/core/model.lisp).

(in-package :sys.cyber)

(defconstant +chan-console+ #o10)
(defconstant +chan-disk+ #o11)
(defconstant +chan-tape+ #o13)
(defconstant +chan-clock+ #o14)

(defun cyber-pp-count ()
  "Number of peripheral processors (10 on 6600, 20 on Cyber 175/865) for the active CYBERHW model."
  (the u32 (with-machine-model (cyberhw) (model-value :pp-count))))

(defun cyber-cm-words-max ()
  "Maximum central memory size in 60-bit words for the active CYBERHW model."
  (the u32 (with-machine-model (cyberhw) (model-value :cm-words-max))))

(defun cyber-cm-words-default ()
  "Default central memory size in 60-bit words for the active CYBERHW model."
  (the u32 (with-machine-model (cyberhw) (model-value :cm-words-default))))

(defun cyber-cp-per-round ()
  "Central processor instructions per microsecond barrel round for the active CYBERHW model."
  (the u32 (with-machine-model (cyberhw) (model-value :cp-per-round))))

(defun cyber-scr-kind ()
  "Status and Control Register kind (0=none, 1=Cyber 170, 2=Cyber 170-865 + ch 17 MCH)."
  (the u32 (with-machine-model (cyberhw) (model-value :scr-kind))))

(defun cyber-mt-ctl ()
  "Default tape controller model (669 or 679) for the active CYBERHW model."
  (the u32 (with-machine-model (cyberhw) (model-value :mt-ctl))))

(defun pp-step (p)
  "Step peripheral processor P by one instruction using the active CYBERHW PP ISA model."
  (declare (type isa.cdc12:cdc12 p))
  (with-machine-model (cyberhw)
    (feature-case
      (:pp170 (isa.cdc12::pp170-step p))
      (t      (isa.cdc12::pp6000-step p))))
  nil)

(defun cp-step (c)
  "Step central processor C by one instruction using the active CYBERHW CP ISA model."
  (declare (type isa.cdc60:cdc60 c))
  (with-machine-model (cyberhw)
    (feature-case
      (:cyber800             (isa.cdc60::cyber865-step c))
      ((:cyber175 :cyber170) (isa.cdc60::cyber175-step c))
      (t                     (isa.cdc60::cdc6600-step c))))
  nil)
