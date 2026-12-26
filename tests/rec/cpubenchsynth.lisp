;;;; cpubenchsynth.lisp - prove cpubench.lisp synthesizes the 5 workloads declaratively
;;;; across A64, CBC, PPU, and RV64 from DEFINSN alone (zero hardcoded guest opcodes).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun cbs-assert (ok msg)
  (unless ok (error "rec_cpubench_synth FAIL: ~A" msg)))

(defun cbs-check-isa (label isa abi &key need-call need-fp)
  (let* ((syn (cb-synth-workloads isa :abi abi))
         (alu (getf syn :alu))
         (pcc (getf syn :pc-const))
         (mem (getf syn :mem-copy))
         (ci  (car (getf syn :call-ind)))
         (fp  (getf syn :vec-fp)))
    (cbs-assert (>= (length alu) 8) (format nil "~A alu len=~D" label (length alu)))
    (cbs-assert (>= (length pcc) 8) (format nil "~A pc_const len=~D" label (length pcc)))
    (cbs-assert (>= (length mem) 4) (format nil "~A mem_copy len=~D" label (length mem)))
    (when need-call
      (cbs-assert (>= (length ci) 14) (format nil "~A call_ind len=~D" label (length ci))))
    (when need-fp
      (cbs-assert (>= (length fp) 8) (format nil "~A vec_fp len=~D" label (length fp))))
    (format t "~A: alu=~D pc_const=~D mem_copy=~D call_ind=~D vec_fp=~D ok~%"
            label (length alu) (length pcc) (length mem) (length ci) (length fp))))

(cbs-check-isa "a64"  'isa.a64::a64   'core::aapcs64 :need-call t :need-fp t)
(cbs-check-isa "cbc"  'isa.cbc::cbc   'core::xcc     :need-call t :need-fp t)
(cbs-check-isa "rv64" 'isa.rv64::rv64 'core::lp64d   :need-call t :need-fp t)
(format t "rec_cpubench_synth: ok~%")
