;;;; cost.lisp - S/390 and z/Architecture instruction cost pricing and GCC-derived IBM z15 CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; IBM z15 (8561) / z16 (3931) 6-wide OoO core with 128-bit Vector Facility
;;;; from GCC gcc/config/s390/s390.cc, 8561.md and 3931.md [GCC16] *(unverified)*.

(in-package :isa.s390)

(defarchcost s390-z15-gcc :isa :s390
  :doc "IBM z15 (8561, 6-wide OoO, 3x FXU, 2x LSU, 2x VFU/VX) z/Architecture core derived from GCC gcc/config/s390/s390.cc and z15/z16 machine descriptions [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "s390" :gcc-tune "z15"
          :issue-width 6 :in-order nil :load-use-latency 4 :mispredict 16
          :l1i-line 256 :l1d-line 256 :gpr-regs 16 :vector-regs 32
          :features ("zarch" "bfp" "vx" "vxe" "vxe2" "misc-ext3"))
  :rows
  ((:alu 1 0.33 "FXU0 FXU1 FXU2") ((:shift :select :setcc :carry :bitmanip) 1 0.5 "FXU0 FXU1")
   (:bitcnt 2 1.0 "FXU0") (:bitdeposit 2 0.5 "FXU0 FXU1") (:branch 1 0.5 "FXU0 FXU2")
   (:mul 4 1.0 "FXD") (:mulh 6 2.0 2 "FXD") (:div32 24 18.0 2 "FXD") (:div64 36 28.0 2 "FXD")
   (:load 4 0.5 "LSU0 LSU1") (:store 1 0.5 "LSU0 LSU1") (:atomic 18 14.0 3 "LSU0") (:fence 12 12.0 "LSU0")
   (:pause 10 10.0 "SYS") (:timestamp 12 12.0 2 "SYS") (:crc 4 1.0 "VFU0") (:libm 22 14.0 16 "VFU0")
   ((:fadd :fmul :fma :fminmax) 6 0.5 "VFU0 VFU1") ((:fround :fcmp :fcvt) 6 1.0 "VFU0 VFU1")
   (:fdiv32 22 16.0 "VFU0") (:fdiv64 30 24.0 "VFU0") (:fsqrt32 24 18.0 "VFU0") (:fsqrt64 32 26.0 "VFU0")
   (:frcp 6 1.0 "VFU0") ((:cvt-i2f :cvt-f2i) 8 1.0 "VFU0") ((:mov-f2i :mov-i2f) 4 1.0 "VFU0")
   ;; z/Architecture Vector Facility (VX / VXE2, 128-bit VRs)
   ((:valu :vcmp :vshift :vblend :vselect) 2 0.5 "VFU0 VFU1")
   ((:vshuf :vwiden :vbitcnt) 3 0.5 "VFU0 VFU1") ((:vmul :vmul32) 5 0.5 "VFU0 VFU1")
   (:vmul64 6 1.0 "VFU0 VFU1") (:vhadd 4 1.0 "VFU0 VFU1") (:vcvt 6 0.5 "VFU0 VFU1")
   (:vperm 3 1.0 "VFU0") ((:vextract :vinsert) 4 1.0 "VFU0") (:clmul 5 1.0 "VFU0") (:crypto 6 1.0 "VFU0")
   (:vload 4 0.5 "LSU0 LSU1") (:vstore 1 0.5 "LSU0 LSU1")))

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
  "-> the cost-entry of S/390 instruction INSN (an insn-info or its name) under MODEL (default S390-Z15-GCC)."
  (let ((i (if (symbolp insn) (s390-find-insn insn isa) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry i model))))

(defun s390-insn-cost-units (insn &optional (model 's390-z15-gcc) isa)
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics."
  (cost-units (s390-insn-cost insn model isa)))
