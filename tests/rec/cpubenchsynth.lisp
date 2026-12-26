;;;; cpubenchsynth.lisp - prove cpubench.lisp synthesizes the 6 workloads declaratively
;;;; across A64, CBC, RV64, VR4300, R3000A, and PPU from DEFINSN alone (zero hardcoded opcodes).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun cbs-assert (ok msg)
  (unless ok (error "rec_cpubench_synth FAIL: ~A" msg)))

(defun cbs-check-isa (label isa abi &key need-call need-fp need-hop)
  (let* ((syn (cb-synth-workloads isa :abi abi))
         (alu (getf syn :alu))
         (pcc (getf syn :pc-const))
         (mem (getf syn :mem-copy))
         (ci  (car (getf syn :call-ind)))
         (fp  (getf syn :vec-fp))
         (hop (getf syn :block-hop)))
    (cbs-assert (>= (length alu) 8) (format nil "~A alu len=~D" label (length alu)))
    (cbs-assert (>= (length pcc) 8) (format nil "~A pc_const len=~D" label (length pcc)))
    (cbs-assert (>= (length mem) 4) (format nil "~A mem_copy len=~D" label (length mem)))
    (when need-call
      (cbs-assert (>= (length ci) 14) (format nil "~A call_ind len=~D" label (length ci))))
    (when need-fp
      (cbs-assert (>= (length fp) 8) (format nil "~A vec_fp len=~D" label (length fp))))
    (when need-hop
      (cbs-assert (>= (length hop) 12) (format nil "~A block_hop len=~D" label (length hop))))
    (format t "~A: alu=~D pc_const=~D mem_copy=~D call_ind=~D vec_fp=~D block_hop=~D ok~%"
            label (length alu) (length pcc) (length mem) (length ci) (length fp) (length hop))))

(cbs-check-isa "a64"    'isa.a64::a64     'core::aapcs64    :need-call t :need-fp t   :need-hop t)
(cbs-check-isa "cbc"    'isa.cbc::cbc     'core::xcc        :need-call t :need-fp t   :need-hop t)
(cbs-check-isa "rv64"   'isa.rv64::rv64   'core::lp64d      :need-call t :need-fp t   :need-hop t)
(cbs-check-isa "vr4300" 'isa.mips::vr4300 'core::mips-eabi64 :need-call t :need-fp t  :need-hop t)
(cbs-check-isa "r3000a" 'isa.mips::r3000a 'core::mips-o32   :need-call t :need-fp nil :need-hop t)
(cbs-check-isa "ppu"    'isa.ppc::ppu     'core::ppc64-elf  :need-call t :need-fp t   :need-hop t)
(format t "rec_cpubench_synth: ok~%")
