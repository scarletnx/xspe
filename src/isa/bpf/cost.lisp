;;;; cost.lisp - eBPF GCC-derived 64-bit JIT/VM cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Derived from GCC gcc/config/bpf/bpf.cc, bpf.md and bpf.opt [GCC16] *(unverified)*:
;;;; eBPF v1..v4 64-bit JIT/VM ISA with guarded divide, atomics and soft-float helpers.

(in-package :isa.bpf)

(defmacro def-bpf-gcc-models ((&key base-props base-rows soft-float (src :gcc-rtx)) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             collect `(defarchcost ,name :isa :bpf :default ,defaultp :src ,src
                        :doc ,doc
                        :props ,props
                        :soft-float ,soft-float
                        :rows ,(append base-rows delta-rows)))))

(def-bpf-gcc-models
    (:base-props (:source "gcc/config/bpf/bpf.cc, bpf.md" :issue-width 2 :jit-vm t
                  :ports ("ALU" "MUL" "DIV" "LSU" "BR" "HELPER"))
     :soft-float (16 20 40 64 44 72 14 10 "HELPER")
     :base-rows
     (((:alu :shift :setcc :bitmanip) 1 0.5 "ALU")
      ((:select :carry :mov-f2i :mov-i2f) 1 0.5 "ALU" :gcc-est)
      (:mul 3 1 "MUL") (:mulh 4 1 2 "MUL" :gcc-est)
      (:div32 12 6 3 "DIV") (:div64 16 10 3 "DIV")
      (:bitcnt 3 1 3 "ALU" :gcc-est) (:bitdeposit 4 2 3 "ALU" :gcc-est) (:crc 8 4 4 "ALU" :gcc-est)
      (:branch 1 0.5 "BR") (:load 4 0.5 "LSU") (:store 1 0.5 "LSU")
      (:atomic 14 14 6 "LSU") (:fence 12 12 2 "LSU" :gcc-est)
      (:pause 10 10 "ALU" :gcc-est) (:timestamp 25 25 8 "HELPER" :gcc-est)))
  ;; Primary default eBPF GCC model (unchanged costs)
  (ebpf-gcc t "v4" "ebpf" (:v1 :v2 :v3 :v4 :alu64 :jmp32 :sdiv :smod :movsx :bswap :gotol :atomics)
   "eBPF 64-bit JIT/VM ISA cost profile derived from GCC bpf.cc/bpf.md ([GCC16] *(unverified)*)" () ())
  ;; GCC -mcpu=v1..v4 ISA versions
  (bpf-v1-gcc nil "v1" "v1" (:v1 :alu64 :jmp64 :xadd)
   "eBPF ISA v1 (-mcpu=v1, 64-bit jumps, unsigned div, XADD) GCC cost model [GCC16] *(unverified)*"
   () ((:div32 18 10 6 "DIV") (:div64 24 14 6 "DIV") (:bitmanip 2 1 "ALU") (:atomic 16 16 8 "LSU")))
  (bpf-v2-gcc nil "v2" "v2" (:v1 :v2 :alu64 :jmp64 :jlt-jle :xadd)
   "eBPF ISA v2 (-mcpu=v2, adds JLT/JLE/JSLT/JSLE) GCC cost model [GCC16] *(unverified)*"
   () ((:div32 18 10 6 "DIV") (:div64 24 14 6 "DIV") (:bitmanip 2 1 "ALU") (:atomic 16 16 8 "LSU")))
  (bpf-v3-gcc nil "v3" "v3" (:v1 :v2 :v3 :alu64 :jmp32 :jlt-jle :atomics)
   "eBPF ISA v3 (-mcpu=v3, adds JMP32 and FETCH/XCHG/CMPXCHG atomics) GCC cost model [GCC16] *(unverified)*"
   () ((:div32 16 8 5 "DIV") (:div64 22 12 5 "DIV") (:bitmanip 2 1 "ALU")))
  (bpf-v4-gcc nil "v4" "v4" (:v1 :v2 :v3 :v4 :alu64 :jmp32 :sdiv :smod :movsx :bswap :gotol :atomics)
   "eBPF ISA v4 (-mcpu=v4, RFC 9669 SDIV/SMOD/MOVSX/BSWAP/GOTOL) GCC cost model [GCC16] *(unverified)*"
   () ()))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bpf-insn-cost (isa instruction &optional (model 'ebpf-gcc))
    "-> the cost entry of BPF INSTRUCTION in ISA under MODEL (default EBPF-GCC)."
    (let ((info (if (symbolp instruction) (find-insn isa instruction) instruction)))
      (cost-sem-entry (insn-body info) model isa info)))

  (defun bpf-insn-cost-units (isa instruction &optional (model 'ebpf-gcc))
    "-> the matcher cost units of BPF INSTRUCTION in ISA under MODEL."
    (cost-units (bpf-insn-cost isa instruction model))))
