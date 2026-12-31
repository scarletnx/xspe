;;;; memfactsa32.lisp - the register-list runs of AArch32's LDM and STM as REC-ACCESS-OF reads them
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One line for each A32 block-transfer variant, IA, IB, DA and DB by load and store: the start offset (:disp)
;;;; and the write-back offset (:wback) are forms of the fields, and the register of pass k is the k-th set bit of
;;;; :list's mask, not a field plus k (the PowerPC lmw/stmw form is register field + k). The pc in the list, a base
;;;; in the list and a misaligned start are per-word refusals of the emitter, which does not exist yet; the facts
;;;; here describe the run of R0-R14 alone.

(in-package :rec)

(dolist (nm '("LDM-A1" "LDMIB-A1" "LDMDA-A1" "LDMDB-A1"
              "STM-A1" "STMIB-A1" "STMDA-A1" "STMDB-A1"))
  (let* ((sym (intern nm :isa.a32))
         (i (find-insn 'isa.a32::a32 sym))
         (a (and i (rec-access-of i 'isa.a32::arm))))
    (format t "~A:~{ ~(~A~)~}~%" nm
            (if a
                (loop for (k v) on a by #'cddr when v
                      append (if (eq v t) (list k) (list k v)))
                (list :no-run)))))
