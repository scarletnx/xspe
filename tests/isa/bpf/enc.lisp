;;;; enc.lisp - BPF checks [RFC9669] [PCAP105].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)

(loop for isa in '(ebpf cbpf) for count in '(165 49) do
  (unless (= (length (isa-insn-list isa)) count) (error "wrong BPF instruction count"))
  (loop for info in (isa-insn-list isa) do
    (let* ((args (loop for (field pos w) in (insn-fields info)
                       append (list (intern (symbol-name field) :keyword) (wrap w (+ pos 1)))))
           (slots (apply #'bpf-assemble isa (insn-name info) args)))
      (multiple-value-bind (form end) (bpf-disassemble isa (coerce slots 'vector))
        (unless (and (= end (length slots)) (eq (car form) (insn-name info))
                     (equal slots (apply #'bpf-assemble isa form)))
          (error "round trip failed ~S ~S" slots form))))))

;; llvm-mc 23.1.6 -triple=bpfel -mcpu=v4 -show-encoding.
(dolist (pair '(((movi :dst 1 :imm -9) #xfffffff7000001b7)
                ((addr :dst 1 :src 2) #x210f)
                ((ldxw :dst 3 :src 10 :off -8) #xfff8a361)
                ((jsgti :dst 1 :off 3 :imm -2) #xfffffffe00030165)
                ((lddw :dst 4 :imm #x123456789abcdef0) #x9abcdef000000418 #x1234567800000000)
                ((exit) #x95)))
  (unless (equal (apply #'bpf-assemble 'ebpf (first pair)) (rest pair))
    (error "LLVM encoding mismatch ~S" pair)))
(unless (and (= -1 (ebpf-decode #xff)) (= -1 (cbpf-decode #x100))
             (equal (bpf-assemble 'cbpf 'jmp-jeq-k :jt 1 :jf 2 :k #x800) '(#x0000080002010015)))
  (error "reserved word or classic field order"))
