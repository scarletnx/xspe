;;;; model.lisp - VAX machine model helpers (zero-cost single revision, opt-in runtime mux).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Resolves model features and properties of family VAXSYS at compile time when a
;;;; single revision is subscribed, or via a compact static-subset CASE over
;;;; MODEL-SELECT-ID when multiple revisions are subscribed (src/core/model.lisp).

(in-package :sys.vax)

(defun vax-pa-bits ()
  "Physical address width in bits (22, 24, or 30) for the active VAX model."
  (the u8 (with-machine-model (vaxsys) (model-value :pa-bits))))

(defun vax-max-ram-bytes ()
  "Maximum main memory capacity in bytes for the active VAX model."
  (the u32 (* (the u32 (with-machine-model (vaxsys) (model-value :max-ram-mib))) #x100000)))

(defun vax-has-sbi-p ()
  "Non-zero when the active VAX model has an SBI/CMI/VAXBI/XMI system bus nexus."
  (the u8
       (with-machine-model (vaxsys)
         (feature-case
           ((:sbi :cmi :vaxbi :xmi) 1)
           (t 0)))))

(defun vax-has-mba-p ()
  "Non-zero when the active VAX model has a MASSBUS adapter (MBA)."
  (the u8
       (with-machine-model (vaxsys)
         (feature-case
           (:mba 1)
           (t 0)))))

(defun vax-has-uba-p ()
  "Non-zero when the active VAX model has a UNIBUS adapter (UBA)."
  (the u8
       (with-machine-model (vaxsys)
         (feature-case
           (:uba 1)
           (t 0)))))

(defun vax-has-qbus-p ()
  "Non-zero when the active VAX model has a Q-bus / CQBIC interconnect."
  (the u8
       (with-machine-model (vaxsys)
         (feature-case
           (:qbus 1)
           (t 0)))))

(defun vax-has-scsi-p ()
  "Non-zero when the active VAX model has an onboard NCR 53C9x SCSI controller."
  (the u8
       (with-machine-model (vaxsys)
         (feature-case
           (:scsi 1)
           (t 0)))))

(defun vax-has-ni-p ()
  "Non-zero when the active VAX model has an SGEC/DEBNA/DEBNI/LANCE network adapter."
  (the u8
       (with-machine-model (vaxsys)
         (feature-case
           (:ni 1)
           (t 0)))))

(defun vax-has-video-p ()
  "Non-zero when the active VAX model has QVSS/QDSS VAXstation graphics."
  (the u8
       (with-machine-model (vaxsys)
         (feature-case
           (:video 1)
           (t 0)))))

(defun vax-cpu-hz ()
  "Nominal instruction/clock rate in Hz for the active VAX model."
  (the u32 (with-machine-model (vaxsys) (model-value :clock-hz))))

(defun vax-video-width ()
  "Display width in pixels for VAXstation graphics (1024 default)."
  (the u32 (with-machine-model (vaxsys) (model-value :video-width))))

(defun vax-video-height ()
  "Display height in pixels for VAXstation graphics (864 default)."
  (the u32 (with-machine-model (vaxsys) (model-value :video-height))))

(defun vax-step-cpu (cpu)
  "Advance CPU by one instruction using the ISA model matching the active VAX system."
  (declare (type vax cpu))
  (with-machine-model (vaxsys)
    (feature-case
      (:cpu-nvax    (isa.vax::nvax-step cpu))
      (:cpu-vax8600 (isa.vax::vax8600-step cpu))
      (:cpu-uvax2   (isa.vax::uvax2-step cpu))
      (t            (isa.vax::vax780-step cpu))))
  nil)
