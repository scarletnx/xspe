;;;; cost.lisp - S/390 and z/Architecture instruction cost pricing and GCC-derived IBM z15 CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers the declarative GCC-derived z/Architecture cost model
;;;; S390-Z15-GCC via DEFARCHCOST (without clobbering *COST-CPU*), modelling
;;;; the IBM z15 (8561) / z16 (3931) wide out-of-order superscalar mainframe
;;;; core with 128-bit Vector Facility (VX/VXE2) from GCC's
;;;; gcc/config/s390/s390.cc, 8561.md (z15) and 3931.md (z16) [GCC16]
;;;; *(unverified)*.

(in-package :isa.s390)

(defarchcost s390-z15-gcc :isa :s390 :unit :cycle
  :doc "IBM z15 (8561, 6-wide OoO, 3x FXU, 2x LSU, 2x VFU/VX) z/Architecture core derived from GCC gcc/config/s390/s390.cc and z15/z16 machine descriptions [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "s390" :gcc-tune "z15"
          :issue-width 6 :in-order nil :load-use-latency 4 :mispredict 16
          :l1i-line 256 :l1d-line 256 :gpr-regs 16 :vector-regs 32
          :features ("zarch" "bfp" "vx" "vxe" "vxe2" "misc-ext3"))
  :rows
  ((:alu        (:x 1   0.33 1 "FXU0 FXU1 FXU2" :gcc))
   (:shift      (:x 1   0.5  1 "FXU0 FXU1"      :gcc))
   (:mul        (:x 4   1.0  1 "FXD"            :gcc))
   (:mulh       (:x 6   2.0  2 "FXD"            :gcc))
   (:div32      (:x 24  18.0 2 "FXD"            :gcc))
   (:div64      (:x 36  28.0 2 "FXD"            :gcc))
   (:select     (:x 1   0.5  1 "FXU0 FXU1"      :gcc))
   (:setcc      (:x 1   0.5  1 "FXU0 FXU1"      :gcc))
   (:carry      (:x 1   0.5  1 "FXU0 FXU1"      :gcc))
   (:bitcnt     (:x 2   1.0  1 "FXU0"           :gcc))
   (:bitmanip   (:x 1   0.5  1 "FXU0 FXU1"      :gcc))
   (:bitdeposit (:x 2   0.5  1 "FXU0 FXU1"      :gcc))
   (:branch     (:x 1   0.5  1 "FXU0 FXU2"      :gcc))
   (:load       (:x 4   0.5  1 "LSU0 LSU1"      :gcc))
   (:store      (:x 1   0.5  1 "LSU0 LSU1"      :gcc))
   (:atomic     (:x 18  14.0 3 "LSU0"           :gcc))
   (:fence      (:x 12  12.0 1 "LSU0"           :gcc))
   (:pause      (:x 10  10.0 1 "SYS"            :gcc))
   (:timestamp  (:x 12  12.0 2 "SYS"            :gcc))
   (:crc        (:x 4   1.0  1 "VFU0"           :gcc))
   (:libm       (:x 22  14.0 16 "VFU0"          :gcc))
   (:fadd       (:x 6   0.5  1 "VFU0 VFU1"      :gcc))
   (:fmul       (:x 6   0.5  1 "VFU0 VFU1"      :gcc))
   (:fma        (:x 6   0.5  1 "VFU0 VFU1"      :gcc))
   (:fdiv32     (:x 22  16.0 1 "VFU0"           :gcc))
   (:fdiv64     (:x 30  24.0 1 "VFU0"           :gcc))
   (:fsqrt32    (:x 24  18.0 1 "VFU0"           :gcc))
   (:fsqrt64    (:x 32  26.0 1 "VFU0"           :gcc))
   (:frcp       (:x 6   1.0  1 "VFU0"           :gcc))
   (:fround     (:x 6   1.0  1 "VFU0 VFU1"      :gcc))
   (:fminmax    (:x 6   0.5  1 "VFU0 VFU1"      :gcc))
   (:fcmp       (:x 6   1.0  1 "VFU0 VFU1"      :gcc))
   (:fcvt       (:x 6   1.0  1 "VFU0 VFU1"      :gcc))
   (:cvt-i2f    (:x 8   1.0  1 "VFU0"           :gcc))
   (:cvt-f2i    (:x 8   1.0  1 "VFU0"           :gcc))
   (:mov-f2i    (:x 4   1.0  1 "VFU0"           :gcc))
   (:mov-i2f    (:x 4   1.0  1 "VFU0"           :gcc))
   ;; z/Architecture Vector Facility (VX / VXE2, 128-bit VRs)
   (:valu       (:x 2   0.5  1 "VFU0 VFU1"      :gcc))
   (:vcmp       (:x 2   0.5  1 "VFU0 VFU1"      :gcc))
   (:vshift     (:x 2   0.5  1 "VFU0 VFU1"      :gcc))
   (:vmul       (:x 5   0.5  1 "VFU0 VFU1"      :gcc))
   (:vmul32     (:x 5   0.5  1 "VFU0 VFU1"      :gcc))
   (:vmul64     (:x 6   1.0  1 "VFU0 VFU1"      :gcc))
   (:vshuf      (:x 3   0.5  1 "VFU0 VFU1"      :gcc))
   (:vperm      (:x 3   1.0  1 "VFU0"           :gcc))
   (:vblend     (:x 2   0.5  1 "VFU0 VFU1"      :gcc))
   (:vselect    (:x 2   0.5  1 "VFU0 VFU1"      :gcc))
   (:vextract   (:x 4   1.0  1 "VFU0"           :gcc))
   (:vinsert    (:x 4   1.0  1 "VFU0"           :gcc))
   (:vwiden     (:x 3   0.5  1 "VFU0 VFU1"      :gcc))
   (:vhadd      (:x 4   1.0  1 "VFU0 VFU1"      :gcc))
   (:vcvt       (:x 6   0.5  1 "VFU0 VFU1"      :gcc))
   (:vbitcnt    (:x 3   0.5  1 "VFU0 VFU1"      :gcc))
   (:vload      (:x 4   0.5  1 "LSU0 LSU1"      :gcc))
   (:vstore     (:x 1   0.5  1 "LSU0 LSU1"      :gcc))
   (:clmul      (:x 5   1.0  1 "VFU0"           :gcc))
   (:crypto     (:x 6   1.0  1 "VFU0"           :gcc))))

(defun s390-find-insn (name &optional isa)
  "Find S/390 instruction NAME in explicit ISA or across loaded S/390 model ISAs (2/4/6-byte)."
  (if isa
      (find-insn isa name)
      (let* ((ms (s390-models))
             (ordered (if (member :zarch ms) (cons :zarch (remove :zarch ms)) ms)))
        (loop for m in ordered
              thereis (loop for len in '(2 4 6)
                            for hit = (find name (isa-insn-list (s390-model-isa m len)) :key #'insn-name)
                            when hit return hit)))))

(defun s390-insn-cost (insn &optional (model 's390-z15-gcc) isa)
  "-> the cost-entry of S/390 instruction INSN (an insn-info or its name) under
   MODEL (default S390-Z15-GCC), and the kind it is priced as; nil without semantics"
  (let ((i (if (symbolp insn) (s390-find-insn insn isa) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry i model))))

(defun s390-insn-cost-units (insn &optional (model 's390-z15-gcc) isa)
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (s390-insn-cost insn model isa)))
