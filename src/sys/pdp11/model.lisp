;;;; model.lisp - PDP-11 machine model helpers (zero-cost single revision, opt-in runtime mux).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Resolves model features and properties of family PDP11SYS at compile time when a
;;;; single revision is subscribed, or via a compact static-subset CASE over
;;;; MODEL-SELECT-ID when multiple revisions are subscribed (src/core/model.lisp).

(in-package :sys.pdp11)

(defun pdp11-addr-bits ()
  "Physical address width in bits (16, 18, or 22) for the active PDP-11 model."
  (the u8 (with-machine-model (pdp11sys) (model-value :addr-bits))))

(defun pdp11-max-ram-bytes ()
  "Maximum main memory capacity in bytes for the active PDP-11 model."
  (the u32 (* (the u32 (with-machine-model (pdp11sys) (model-value :max-ram-kib))) 1024)))

(defun pdp11-iopage-base ()
  "Base physical address of the 8 KiB UNIBUS/Q-bus I/O page for the active model."
  (the u32
       (with-machine-model (pdp11sys)
         (feature-case
           (:addr22 #o17760000)
           (:addr18 #o760000)
           (t #o160000)))))

(defun pdp11-has-massbus-p ()
  "Non-zero when the active PDP-11 model has a MASSBUS adapter (RH70 on 11/70)."
  (the u8
       (with-machine-model (pdp11sys)
         (feature-case
           (:massbus 1)
           (t 0)))))

(defun pdp11-has-uba-p ()
  "Non-zero when the active PDP-11 model has a 22-bit UNIBUS map (UBA)."
  (the u8
       (with-machine-model (pdp11sys)
         (feature-case
           (:uba 1)
           (t 0)))))

(defun pdp11-qbus-p ()
  "Non-zero when the active PDP-11 model uses a Q-bus backplane."
  (the u8
       (with-machine-model (pdp11sys)
         (feature-case
           (:qbus 1)
           (t 0)))))

(defun pdp11-unibus-p ()
  "Non-zero when the active PDP-11 model uses a UNIBUS backplane."
  (the u8
       (with-machine-model (pdp11sys)
         (feature-case
           (:unibus 1)
           (t 0)))))

(defun pdp11-cpu-hz ()
  "Nominal instruction/clock rate in Hz for the active PDP-11 model."
  (the u32 (with-machine-model (pdp11sys) (model-value :clock-hz))))

(defun pdp11-step-cpu (cpu)
  "Advance CPU by one instruction using the ISA model matching the active PDP-11 board."
  (declare (type pdp11 cpu))
  (with-machine-model (pdp11sys)
    (feature-case
      (:cpu-j11      (isa.pdp11::j11-step cpu))
      (:cpu-1170f    (isa.pdp11::pdp1170f-step cpu))
      (:cpu-1160     (isa.pdp11::pdp1160-step cpu))
      (:cpu-1145f    (isa.pdp11::pdp1145f-step cpu))
      (:cpu-1144c    (isa.pdp11::pdp1144c-step cpu))
      (:cpu-1134f    (isa.pdp11::pdp1134f-step cpu))
      (:cpu-1134     (isa.pdp11::pdp1134-step cpu))
      (:cpu-lsi11kev (isa.pdp11::lsi11kev-step cpu))
      (t             (isa.pdp11::lsi11-step cpu))))
  nil)

(defun pdp11-start-cpu (cpu pc sp)
  "Initialize CPU at PC and SP using the ISA model matching the active PDP-11 board."
  (declare (type pdp11 cpu) (type u16 pc sp))
  (with-machine-model (pdp11sys)
    (feature-case
      (:cpu-j11      (isa.pdp11::j11-start cpu pc sp))
      (:cpu-1170f    (isa.pdp11::pdp1170f-start cpu pc sp))
      (:cpu-1160     (isa.pdp11::pdp1160-start cpu pc sp))
      (:cpu-1145f    (isa.pdp11::pdp1145f-start cpu pc sp))
      (:cpu-1144c    (isa.pdp11::pdp1144c-start cpu pc sp))
      (:cpu-1134f    (isa.pdp11::pdp1134f-start cpu pc sp))
      (:cpu-1134     (isa.pdp11::pdp1134-start cpu pc sp))
      (:cpu-lsi11kev (isa.pdp11::lsi11kev-start cpu pc sp))
      (t             (isa.pdp11::lsi11-start cpu pc sp))))
  nil)
