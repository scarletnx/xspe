;;;; mipsplans.lisp - sharded MIPS -> cross-host auto-pair plans (mipsa64, mipsppc), loaded right after isel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after XSPE_ISEL_MIPSA64 or XSPE_ISEL_MIPSPPC (before src/rec/) by cross-host rec tests
;;;; (rec_n64_a64, rec_n64_ppc, rec_vr4300_fpu_ppc, rec_cpubench_vr4300_ppc_smoke, rec_r5900_ppc) and their
;;;; parallel search fixtures. Runs each loaded MIPS guest ISA in parallel shards (8 for 64-bit CPUs, 4 for
;;;; RSP) and merges them into the pair's *<pair>-auto* variable in DEFINE-AUTO-PAIR multi-guest order.

(in-package :isel)

(defvar *mips-sharded-vr4300* nil "sharded vr4300 (plans . refusals)")
(defvar *mips-sharded-rsp* nil "sharded rsp (plans . refusals)")
(defvar *mips-sharded-r5900* nil "sharded r5900 (plans . refusals)")
(defvar *mips-sharded-r3000a* nil "sharded r3000a (plans . refusals)")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let* ((host (cond ((boundp '*mipsa64-auto*) :a64)
                     ((boundp '*mipsppc-auto*) :ppc)
                     (t (error "mipsplans.lisp: neither *mipsa64-auto* nor *mipsppc-auto* is defined"))))
         (auto-var (if (eq host :a64) '*mipsa64-auto* '*mipsppc-auto*))
         (guest-defs (list (list 'isa.mips::r3000a 8 '*mips-sharded-r3000a*)
                           (list 'isa.mips::r5900  8 '*mips-sharded-r5900*)
                           (list 'isa.mips::rsp    4 '*mips-sharded-rsp*)
                           (list 'isa.mips::vr4300 8 '*mips-sharded-vr4300*)))
         (loaded (remove-if-not (lambda (d)
                                  (and (gethash (first d) core::*isas*)
                                       (isa-insn-list (first d))))
                                guest-defs))
         (specs (loop for (g parts var) in loaded
                      for what = (format nil "~(~A~) -> ~(~A~), every instruction" g host)
                      for key = (format nil "~(~A~)-~(~A~)" g host)
                      collect (let ((g g) (what what))
                                (list :key key :what what :isa g :parts parts :auto t :var var
                                      :search (lambda (part parts cache-file)
                                                (auto-pair-plans what g (isel-host host)
                                                                 :part part :parts parts
                                                                 :cache-file cache-file)))))))
    (when (and specs (run-sharded-plans specs))
      (let ((isas (mapcar #'first loaded))
            (pls nil) (refs nil))
        (dolist (d loaded)
          (destructuring-bind (g parts var) d
            (declare (ignore parts))
            (let ((r (symbol-value var)))
              (dolist (e (car r)) (push (list* (first e) g (cdr e)) pls))
              (dolist (e (cdr r)) (push (list (first e) g (second e)) refs)))))
        (setf (symbol-value auto-var)
              (cons (sort-multi-plans-by-insn isas pls)
                    (sort-multi-plans-by-insn isas refs)))))))
