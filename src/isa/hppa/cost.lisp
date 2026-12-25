;;;; cost.lisp - PA-RISC (HPPA) instruction cost pricing and GCC-derived PA-8000 CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers the declarative GCC-derived PA-RISC cost model HPPA-PA8000-GCC
;;;; via DEFARCHCOST (without clobbering *COST-CPU*), modelling the HP PA-8000
;;;; (PA-RISC 2.0, 4-wide out-of-order superscalar with dual ALU, dual
;;;; Shift/Merge, dual LSU, dual FMAC and dual FDIV units) from GCC's
;;;; gcc/config/pa/pa.cc and pa-8000.md [GCC16] *(unverified)*.

(in-package :isa.hppa)

(defarchcost hppa-pa8000-gcc :isa :hppa :unit :cycle
  :doc "HP PA-8000 (PA-RISC 2.0, 4-wide OoO, 2x ALU, 2x Shift/Merge, 2x LSU, 2x FMAC) derived from GCC gcc/config/pa/pa.cc and pa-8000.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "pa" :gcc-tune "8000"
          :issue-width 4 :in-order nil :load-use-latency 3 :mispredict 8
          :l1i-line 32 :l1d-line 32 :gpr-regs 32 :vector-regs 0
          :features ("pa20" "max2" "fmpyfadd"))
  :rows
  ((:alu        (:x 1   0.5  1 "ALU0 ALU1"     :gcc))
   (:shift      (:x 1   0.5  1 "SM0 SM1"       :gcc))
   (:mul        (:x 5   1.0  2 "FMAC0 FMAC1"   :gcc))
   (:mulh       (:x 6   1.0  2 "FMAC0 FMAC1"   :gcc))
   (:div32      (:x 32  32.0 8 "ALU0"          :gcc))
   (:div64      (:x 64  64.0 16 "ALU0"         :gcc))
   (:select     (:x 1   0.5  1 "ALU0 ALU1"     :gcc))
   (:setcc      (:x 1   0.5  1 "ALU0 ALU1"     :gcc))
   (:carry      (:x 1   0.5  1 "ALU0 ALU1"     :gcc))
   (:bitcnt     (:x 3   1.0  2 "SM0 SM1"       :gcc))
   (:bitmanip   (:x 1   0.5  1 "SM0 SM1"       :gcc))
   (:bitdeposit (:x 1   0.5  1 "SM0 SM1"       :gcc))
   (:branch     (:x 1   1.0  1 "ALU0"          :gcc))
   (:load       (:x 3   0.5  1 "LS0 LS1"       :gcc))
   (:store      (:x 1   0.5  1 "LS0 LS1"       :gcc))
   (:atomic     (:x 18  16.0 2 "LS0"           :gcc))
   (:fence      (:x 8   8.0  1 "LS0"           :gcc))
   (:pause      (:x 4   4.0  1 "SYS"           :gcc))
   (:timestamp  (:x 4   2.0  1 "SYS"           :gcc))
   (:crc        (:x 12  8.0  4 "ALU0 ALU1"     :gcc))
   (:libm       (:x 24  18.0 16 "FMAC0"        :gcc))
   (:fadd       (:x 3   0.5  1 "FMAC0 FMAC1"   :gcc))
   (:fmul       (:x 3   0.5  1 "FMAC0 FMAC1"   :gcc))
   (:fma        (:x 3   0.5  1 "FMAC0 FMAC1"   :gcc))
   (:fdiv32     (:x 17  17.0 1 "FDIV0 FDIV1"   :gcc))
   (:fdiv64     (:x 31  31.0 1 "FDIV0 FDIV1"   :gcc))
   (:fsqrt32    (:x 17  17.0 1 "FDIV0 FDIV1"   :gcc))
   (:fsqrt64    (:x 31  31.0 1 "FDIV0 FDIV1"   :gcc))
   (:frcp       (:x 6   2.0  1 "FMAC0"         :gcc))
   (:fround     (:x 3   0.5  1 "FMAC0 FMAC1"   :gcc))
   (:fminmax    (:x 3   0.5  1 "FMAC0 FMAC1"   :gcc))
   (:fcmp       (:x 3   1.0  1 "FMAC0 FMAC1"   :gcc))
   (:fcvt       (:x 3   0.5  1 "FMAC0 FMAC1"   :gcc))
   (:cvt-i2f    (:x 5   1.0  2 "FMAC0"         :gcc))
   (:cvt-f2i    (:x 5   1.0  2 "FMAC0"         :gcc))
   (:mov-f2i    (:x 5   1.0  2 "LS0 LS1"       :gcc))
   (:mov-i2f    (:x 5   1.0  2 "LS0 LS1"       :gcc))
   ;; PA-RISC 2.0 MAX-2 64-bit halfword multimedia extensions
   (:valu       (:x 1   0.5  1 "ALU0 ALU1"     :gcc))
   (:vshift     (:x 1   0.5  1 "SM0 SM1"       :gcc))
   (:vshuf      (:x 1   0.5  1 "SM0 SM1"       :gcc))
   (:vperm      (:x 1   0.5  1 "SM0 SM1"       :gcc))
   (:vload      (:x 3   0.5  1 "LS0 LS1"       :gcc))
   (:vstore     (:x 1   0.5  1 "LS0 LS1"       :gcc))))

(defun hppa-find-insn (name &optional isa)
  "Find PA-RISC instruction NAME in explicit ISA or across loaded HPPA model ISAs."
  (if isa
      (find-insn isa name)
      (let* ((ms (hppa-models))
             (ordered (if (member :hppa64 ms) (cons :hppa64 (remove :hppa64 ms)) ms)))
        (loop for m in ordered
              for hit = (find name (isa-insn-list (hppa-model-isa m)) :key #'insn-name)
              when hit return hit))))

(defun hppa-insn-cost (insn &optional (model 'hppa-pa8000-gcc) isa)
  "-> the cost-entry of PA-RISC instruction INSN (an insn-info or its name) under
   MODEL (default HPPA-PA8000-GCC), and the kind it is priced as; nil without semantics"
  (let ((i (if (symbolp insn) (hppa-find-insn insn isa) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry i model))))

(defun hppa-insn-cost-units (insn &optional (model 'hppa-pa8000-gcc) isa)
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (hppa-insn-cost insn model isa)))
