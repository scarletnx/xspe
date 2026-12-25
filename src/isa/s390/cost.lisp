;;;; cost.lisp - S/390 and z/Architecture instruction cost pricing and GCC-derived CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCC -march/-mtune models for IBM zSeries / System z (z900..z17) derived from
;;;; GCC gcc/config/s390/s390.cc and 2064.md..9175.md [GCC16] *(unverified)*.

(in-package :isa.s390)

(defmacro define-s390-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu arch doc . kw) in specs
             collect
             (destructuring-bind (&key (w 2) (io t) (ld 3) (mp 10) (mul 5) (d32 32) (d64 50)
                                       (fa 6) (fm 6) (fd32 26) (fd64 34) vx feat default)
                 kw
               (let* ((alu-r (cond ((>= w 6) 0.33) ((>= w 3) 0.5) ((>= w 2) 0.5) (t 1.0)))
                      (alu-p (cond ((>= w 6) "FXU0 FXU1 FXU2") ((>= w 2) "FXU0 FXU1") (t "FXU0")))
                      (lsu-r (if (>= w 3) 0.5 1.0))
                      (lsu-p (if (>= w 3) "LSU0 LSU1" "LSU0"))
                      (fp-r (if vx 0.5 1.0))
                      (fp-p (if vx "VFU0 VFU1" "FPU0")))
                 `(defarchcost ,name :isa :s390 :default ,default
                    :doc ,(format nil "~A derived from GCC gcc/config/s390/s390.cc [GCC16] *(unverified)*" doc)
                    :props (:source :gcc :priority :gcc :gcc-backend "s390"
                            :gcc-cpu ,cpu :gcc-tune ,cpu :arch ,arch
                            :issue-width ,w :in-order ,io :load-use-latency ,ld :mispredict ,mp
                            :l1i-line 256 :l1d-line 256 :gpr-regs 16 :vector-regs ,(if vx 32 0)
                            :cpu-features ,feat :features ,feat)
                    :rows
                    ((:alu 1 ,alu-r ,alu-p)
                     ((:shift :select :setcc :carry :bitmanip) 1 ,(if (>= w 2) 0.5 1.0) ,(if (>= w 2) "FXU0 FXU1" "FXU0"))
                     (:bitcnt 2 1.0 "FXU0") (:bitdeposit 2 ,(if (>= w 2) 0.5 1.0) ,(if (>= w 2) "FXU0 FXU1" "FXU0"))
                     (:branch 1 ,(if (>= w 6) 0.5 1.0) ,(if (>= w 6) "FXU0 FXU2" "FXU0"))
                     (:mul ,mul 1.0 "FXD") (:mulh ,(+ mul 2) 2.0 2 "FXD")
                     (:div32 ,d32 ,(float (max 1 (- d32 6)) 1.0) 2 "FXD")
                     (:div64 ,d64 ,(float (max 1 (- d64 8)) 1.0) 2 "FXD")
                     (:load ,ld ,lsu-r ,lsu-p) (:store 1 ,lsu-r ,lsu-p)
                     (:atomic 18 14.0 3 "LSU0") (:fence 12 12.0 "LSU0")
                     (:pause 10 10.0 "SYS") (:timestamp 12 12.0 2 "SYS")
                     (:crc ,(if vx 4 10) ,(if vx 1.0 4.0) ,(if vx "VFU0" "FXU0"))
                     (:libm 22 14.0 16 ,(if vx "VFU0" "FPU0"))
                     ((:fadd :fminmax) ,fa ,fp-r ,fp-p)
                     ((:fmul :fma) ,fm ,fp-r ,fp-p)
                     ((:fround :fcmp :fcvt) ,fa 1.0 ,fp-p)
                     (:fdiv32 ,fd32 ,(float (max 1 (- fd32 6)) 1.0) ,(if vx "VFU0" "FPU0"))
                     (:fdiv64 ,fd64 ,(float (max 1 (- fd64 6)) 1.0) ,(if vx "VFU0" "FPU0"))
                     (:fsqrt32 ,(+ fd32 2) ,(float (max 1 (- fd32 4)) 1.0) ,(if vx "VFU0" "FPU0"))
                     (:fsqrt64 ,(+ fd64 2) ,(float (max 1 (- fd64 4)) 1.0) ,(if vx "VFU0" "FPU0"))
                     (:frcp ,fa 1.0 ,(if vx "VFU0" "FPU0"))
                     ((:cvt-i2f :cvt-f2i) ,(+ fa 2) 1.0 ,(if vx "VFU0" "FPU0"))
                     ((:mov-f2i :mov-i2f) 4 1.0 ,(if vx "VFU0" "FPU0"))
                     ,@(when vx
                         `(((:valu :vcmp :vshift :vblend :vselect) 2 0.5 "VFU0 VFU1")
                           ((:vshuf :vwiden :vbitcnt) 3 0.5 "VFU0 VFU1")
                           ((:vmul :vmul32) 5 0.5 "VFU0 VFU1")
                           (:vmul64 6 1.0 "VFU0 VFU1") (:vhadd 4 1.0 "VFU0 VFU1")
                           (:vcvt ,fa 0.5 "VFU0 VFU1") (:vperm 3 1.0 "VFU0")
                           ((:vextract :vinsert) 4 1.0 "VFU0")
                           (:clmul 5 1.0 "VFU0") (:crypto 6 1.0 "VFU0")
                           (:vload ,ld 0.5 "LSU0 LSU1") (:vstore 1 0.5 "LSU0 LSU1"))))))))))

(define-s390-gcc-models
  (s390-z900-gcc "z900" "arch5" "IBM z900 (2064, 1-wide in-order) z/Architecture core"
   :w 1 :io t :ld 2 :mp 6 :mul 8 :d32 44 :d64 68 :fa 5 :fm 7 :fd32 30 :fd64 36
   :feat ("zarch" "bfp"))
  (s390-z990-gcc "z990" "arch6" "IBM z990 (2084, 2-wide in-order) z/Architecture core"
   :w 2 :io t :ld 2 :mp 7 :mul 6 :d32 38 :d64 58 :fa 5 :fm 6 :fd32 28 :fd64 34
   :feat ("zarch" "bfp" "ldisp"))
  (s390-z9-109-gcc "z9-109" "arch7" "IBM z9-109 (2094, 2-wide in-order) z/Architecture core"
   :w 2 :io t :ld 2 :mp 7 :mul 6 :d32 36 :d64 56 :fa 5 :fm 6 :fd32 28 :fd64 34
   :feat ("zarch" "bfp" "ldisp" "extimm"))
  (s390-z9-ec-gcc "z9-ec" "arch7" "IBM z9-EC (2094+DFP, 2-wide in-order) z/Architecture core"
   :w 2 :io t :ld 2 :mp 7 :mul 6 :d32 36 :d64 56 :fa 5 :fm 6 :fd32 28 :fd64 34
   :feat ("zarch" "bfp" "ldisp" "extimm" "dfp"))
  (s390-z10-gcc "z10" "arch8" "IBM z10 (2097, 2-wide high-frequency in-order) z/Architecture core"
   :w 2 :io t :ld 3 :mp 10 :mul 5 :d32 32 :d64 50 :fa 6 :fm 6 :fd32 28 :fd64 36
   :feat ("zarch" "bfp" "ldisp" "extimm" "dfp" "gie"))
  (s390-z196-gcc "z196" "arch9" "IBM z196 (2817, 3-wide OoO) z/Architecture core"
   :w 3 :io nil :ld 4 :mp 14 :mul 5 :d32 30 :d64 46 :fa 6 :fm 6 :fd32 26 :fd64 34
   :feat ("zarch" "bfp" "ldisp" "extimm" "dfp" "gie" "highword" "distinct-ops" "popcnt"))
  (s390-zec12-gcc "zEC12" "arch10" "IBM zEC12 (2827, 3-wide OoO) z/Architecture core"
   :w 3 :io nil :ld 4 :mp 14 :mul 5 :d32 28 :d64 44 :fa 6 :fm 6 :fd32 26 :fd64 34
   :feat ("zarch" "bfp" "ldisp" "extimm" "dfp" "gie" "highword" "distinct-ops" "popcnt" "misc-ext" "htm"))
  (s390-z13-gcc "z13" "arch11" "IBM z13 (2964, 6-wide OoO, VX) z/Architecture core"
   :w 6 :io nil :ld 4 :mp 16 :mul 5 :d32 26 :d64 40 :fa 6 :fm 6 :fd32 24 :fd64 32 :vx t
   :feat ("zarch" "bfp" "vx" "lsc2"))
  (s390-z14-gcc "z14" "arch12" "IBM z14 (3906, 6-wide OoO, VX/VXE) z/Architecture core"
   :w 6 :io nil :ld 4 :mp 16 :mul 4 :d32 25 :d64 38 :fa 6 :fm 6 :fd32 23 :fd64 31 :vx t
   :feat ("zarch" "bfp" "vx" "vxe" "misc-ext2"))
  (s390-z15-gcc "z15" "arch13" "IBM z15 (8561, 6-wide OoO, 3x FXU, 2x LSU, 2x VFU/VX) z/Architecture core"
   :w 6 :io nil :ld 4 :mp 16 :mul 4 :d32 24 :d64 36 :fa 6 :fm 6 :fd32 22 :fd64 30 :vx t :default t
   :feat ("zarch" "bfp" "vx" "vxe" "vxe2" "misc-ext3"))
  (s390-z16-gcc "z16" "arch14" "IBM z16 (3931, 6-wide OoO, VX/VXE2/NNPA) z/Architecture core"
   :w 6 :io nil :ld 4 :mp 16 :mul 4 :d32 22 :d64 34 :fa 6 :fm 6 :fd32 21 :fd64 29 :vx t
   :feat ("zarch" "bfp" "vx" "vxe" "vxe2" "misc-ext3" "nnpa"))
  (s390-z17-gcc "z17" "arch15" "IBM z17 (9175, 6-wide OoO, VX/VXE3/NNPA) z/Architecture core"
   :w 6 :io nil :ld 4 :mp 16 :mul 4 :d32 20 :d64 32 :fa 5 :fm 5 :fd32 20 :fd64 28 :vx t
   :feat ("zarch" "bfp" "vx" "vxe" "vxe2" "vxe3" "misc-ext4" "nnpa")))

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
