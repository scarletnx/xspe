;;;; model.lisp - CDC 1604 / 3000-series machine model helpers (zero-cost single revision, runtime mux).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Resolves properties and features of family CDC48HW at compile time when a
;;;; single revision is subscribed, or via a compact static-subset CASE over
;;;; MODEL-SELECT-ID when multiple revisions are subscribed (src/core/model.lisp).

(in-package :sys.cdc48)

(defun cdc48-word-bits ()
  "Word width in bits (48 on 1604/3600, 24 on 3300) for the active CDC48HW model."
  (the u32 (with-machine-model (cdc48hw) (model-value :word-bits))))

(defun cdc48-mwords ()
  "Core storage size in words (32768 on 1604, 262144 on 3300/3600) for the active CDC48HW model."
  (the u32 (with-machine-model (cdc48hw) (model-value :mwords))))

(defun cdc48-octal-digits ()
  "Octal digits per word (16 for 48-bit, 8 for 24-bit) for the active CDC48HW model."
  (the u32 (if (= (cdc48-word-bits) 24) 8 16)))

(defun cdc48-origins-p ()
  "1 when core exceeds 32768 words so @OOOOOO 18-bit origins are enabled, else 0."
  (the u8 (if (> (cdc48-mwords) 32768) 1 0)))

(defun cdc48-usec ()
  "Nominal microseconds per instruction for the active CDC48HW model."
  (the u32 (with-machine-model (cdc48hw) (model-value :usec))))

(defun cdc48-cards-p ()
  "1 when the active CDC48HW model has a card reader (EXF 0034 / 0234), else 0."
  (the u8 (with-machine-model (cdc48hw) (feature-case (:cards 1) (t 0)))))

(defun cdc48-banked-p ()
  "1 when the active CDC48HW model has OB/IB bank registers and storage protect, else 0."
  (the u8 (with-machine-model (cdc48hw) (feature-case ((:banked :paged) 1) (t 0)))))

(defun cdc48-paged-p ()
  "1 when the active CDC48HW model has the 16-entry Page Index File (PIF), else 0."
  (the u8 (with-machine-model (cdc48hw) (feature-case (:paged 1) (t 0)))))

(defun cdc48-shown-b ()
  "Number of index registers (B1..BN) printed in the status report (2 on 48-bit, 3 on 24-bit)."
  (the u32 (if (= (cdc48-word-bits) 24) 3 2)))

(defun cdc48-write-model-name ()
  "Write the active model's short name (cdc1604, cdc3300, or cdc3600) to host output."
  (with-machine-model (cdc48hw)
    (feature-case
      (:cdc3300 (host-write-string "cdc3300"))
      (:cdc3600 (host-write-string "cdc3600"))
      (t        (host-write-string "cdc1604"))))
  nil)

(defun cdc48-start-cpu (cpu start)
  "Start CPU at word address START using the ISA model matching the active CDC48HW model."
  (declare (type cdc48 cpu) (type u32 start))
  (with-machine-model (cdc48hw)
    (feature-case
      (:word24 (isa.cdc48::cdc3300-start cpu start))
      (:banked (isa.cdc48::cdc3600-start cpu start))
      (t       (isa.cdc48::cdc1604-start cpu start))))
  nil)

(defun cdc48-step-cpu (cpu)
  "Step CPU by one instruction using the ISA model matching the active CDC48HW model."
  (declare (type cdc48 cpu))
  (with-machine-model (cdc48hw)
    (feature-case
      (:word24 (isa.cdc48::cdc3300-step cpu))
      (:banked (isa.cdc48::cdc3600-step cpu))
      (t       (isa.cdc48::cdc1604-step cpu))))
  nil)
