;;;; cost.lisp - Blackfin GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Analog Devices Blackfin 10-stage in-order VLIW DSP cost models from GCC
;;;; gcc/config/bfin/bfin.cc, bfin.md and bfin-opts.h [GCC16] *(unverified)*.

(in-package :isa.bfin)

(defmacro def-bfin-gcc-models ((&key base-props base-rows soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             collect `(defarchcost ,name :isa :bfin :default ,defaultp
                        :doc ,doc
                        :props ,props
                        :soft-float ,soft-float
                        :rows ,(append base-rows delta-rows)))))

(def-bfin-gcc-models
    (:base-props (:gcc-backend "bfin" :word-bits 32 :gpr-regs 16 :vector-regs 8
                  :dispatch 3 :issue-width 3 :vliw-packet-bits 64 :pipeline :in-order-10stage
                  :load-use-latency 4 :taken-branch-penalty 4 :mispredict 4
                  :has-hw-mul t :has-hw-div nil :has-fpu nil :soft-float t :has-dsp-simd t
                  :ports ("ALU" "MAC" "SHFT" "DAG0" "DAG1" "BR"))
     :soft-float (35 30 80 220 90 240 30 16)
     :base-rows
     (((:alu :select :setcc :carry :bitcnt :timestamp :mov-f2i :mov-i2f) 1 1 "ALU")
      ((:shift :bitmanip :bitdeposit) 1 1 "SHFT") ((:mul :mulh) 3 1 "MAC")
      (:div32 34 34 33 "ALU") (:div64 180 180 90 :libgcc) (:crc 8 8 8 "ALU")
      (:branch 4 1 "BR") ((:fence :pause) 4 4 "BR")
      (:load 4 0.5 "DAG0 DAG1") (:store 1 1 "DAG0") (:atomic 4 4 "DAG0")
      ;; Dual 16-bit and quad 8-bit Blackfin DSP/video vector operations
      ((:valu :vcmp :vsad :vshuf) 1 1 "ALU") (:vshift 1 1 "SHFT") (:vmul 1 0.5 "MAC")
      (:vload 4 0.5 "DAG0 DAG1") (:vstore 1 1 "DAG0")))
  ;; Primary default Blackfin GCC model (unchanged costs)
  (bfin-gcc t "bf533" "bfin" (:dsp-simd :hw-loop :mac :vliw64)
   "Analog Devices Blackfin DSP 10-stage in-order VLIW GCC cost model [GCC16] *(unverified)*" () ())
  ;; BF51x series (low-power Blackfin with Lockbox/OTP)
  (bf512-gcc nil "bf512" "bf51x" (:bf51x :dsp-simd :hw-loop :mac :vliw64)
   "Blackfin BF512 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf514-gcc nil "bf514" "bf51x" (:bf51x :dsp-simd :hw-loop :mac :vliw64 :rsi)
   "Blackfin BF514 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf516-gcc nil "bf516" "bf51x" (:bf51x :dsp-simd :hw-loop :mac :vliw64 :emac)
   "Blackfin BF516 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf518-gcc nil "bf518" "bf51x" (:bf51x :dsp-simd :hw-loop :mac :vliw64 :emac :ptp)
   "Blackfin BF518 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  ;; BF52x series (low-power Blackfin with Lockbox/USB/EMAC)
  (bf522-gcc nil "bf522" "bf52x" (:bf52x :dsp-simd :hw-loop :mac :vliw64)
   "Blackfin BF522 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf523-gcc nil "bf523" "bf52x" (:bf52x :dsp-simd :hw-loop :mac :vliw64 :ppi)
   "Blackfin BF523 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf524-gcc nil "bf524" "bf52x" (:bf52x :dsp-simd :hw-loop :mac :vliw64 :ppi :nfc)
   "Blackfin BF524 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf525-gcc nil "bf525" "bf52x" (:bf52x :dsp-simd :hw-loop :mac :vliw64 :usb)
   "Blackfin BF525 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf526-gcc nil "bf526" "bf52x" (:bf52x :dsp-simd :hw-loop :mac :vliw64 :emac)
   "Blackfin BF526 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf527-gcc nil "bf527" "bf52x" (:bf52x :dsp-simd :hw-loop :mac :vliw64 :emac :usb)
   "Blackfin BF527 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  ;; BF53x classic series
  (bf531-gcc nil "bf531" "bf53x" (:bf53x :dsp-simd :hw-loop :mac :vliw64)
   "Blackfin BF531 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf532-gcc nil "bf532" "bf53x" (:bf53x :dsp-simd :hw-loop :mac :vliw64)
   "Blackfin BF532 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf533-gcc nil "bf533" "bf53x" (:bf53x :dsp-simd :hw-loop :mac :vliw64)
   "Blackfin BF533 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf534-gcc nil "bf534" "bf53x" (:bf53x :dsp-simd :hw-loop :mac :vliw64 :can)
   "Blackfin BF534 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf536-gcc nil "bf536" "bf53x" (:bf53x :dsp-simd :hw-loop :mac :vliw64 :emac :can)
   "Blackfin BF536 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf537-gcc nil "bf537" "bf53x" (:bf53x :dsp-simd :hw-loop :mac :vliw64 :emac :can)
   "Blackfin BF537 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf538-gcc nil "bf538" "bf53x" (:bf53x :dsp-simd :hw-loop :mac :vliw64 :can :multi-sport)
   "Blackfin BF538 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  (bf539-gcc nil "bf539" "bf53x" (:bf53x :dsp-simd :hw-loop :mac :vliw64 :can :mxvr)
   "Blackfin BF539 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*" () ())
  ;; BF54x high-bandwidth DDR/L1 series
  (bf542-gcc nil "bf542" "bf54x" (:bf54x :dsp-simd :hw-loop :mac :vliw64 :ddr)
   "Blackfin BF542 10-stage VLIW DSP (DDR) GCC cost model [GCC16] *(unverified)*" (:sdram-ddr t) ())
  (bf544-gcc nil "bf544" "bf54x" (:bf54x :dsp-simd :hw-loop :mac :vliw64 :ddr :can)
   "Blackfin BF544 10-stage VLIW DSP (DDR) GCC cost model [GCC16] *(unverified)*" (:sdram-ddr t) ())
  (bf547-gcc nil "bf547" "bf54x" (:bf54x :dsp-simd :hw-loop :mac :vliw64 :ddr :usb)
   "Blackfin BF547 10-stage VLIW DSP (DDR) GCC cost model [GCC16] *(unverified)*" (:sdram-ddr t) ())
  (bf548-gcc nil "bf548" "bf54x" (:bf54x :dsp-simd :hw-loop :mac :vliw64 :ddr :usb :can)
   "Blackfin BF548 10-stage VLIW DSP (DDR) GCC cost model [GCC16] *(unverified)*" (:sdram-ddr t) ())
  (bf549-gcc nil "bf549" "bf54x" (:bf54x :dsp-simd :hw-loop :mac :vliw64 :ddr :usb :can :mxvr)
   "Blackfin BF549 10-stage VLIW DSP (DDR) GCC cost model [GCC16] *(unverified)*" (:sdram-ddr t) ())
  ;; BF561 symmetric dual-core Blackfin
  (bf561-gcc nil "bf561" "bf56x" (:bf56x :dual-core :dsp-simd :hw-loop :mac :vliw64)
   "Blackfin BF561 dual-core 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*"
   (:cores 2) ((:atomic 6 6 "DAG0") (:fence 6 6 "BR")))
  ;; BF592 SRAM-only (no L1 cache) low-cost Blackfin
  (bf592-gcc nil "bf592" "bf59x" (:bf59x :sram-only :dsp-simd :hw-loop :mac :vliw64)
   "Blackfin BF592 SRAM-only 10-stage VLIW DSP GCC cost model [GCC16] *(unverified)*"
   (:load-use-latency 3) ((:load 3 0.5 "DAG0 DAG1") (:vload 3 0.5 "DAG0 DAG1"))))

(def-isa-cost-accessors bfin :isas (bfin16 bfin32) :default-model bfin-gcc)
