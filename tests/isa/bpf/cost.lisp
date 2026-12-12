;;;; cost.lisp - BPF checks [RFC9669] [PCAP105].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)

(dolist (isa '(ebpf cbpf))
  (dolist (info (isa-insn-list isa))
    (let ((units (bpf-insn-cost-units isa info)))
      (unless (and (numberp units) (>= units 0))
        (error "unpriced BPF instruction ~A" (insn-name info))))))
