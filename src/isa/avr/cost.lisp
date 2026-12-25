;;;; cost.lisp - AVR GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 8-bit Harvard AVR (avr2..avr6, avrxmega2..7, avrtiny) cycle cost models
;;;; from GCC gcc/config/avr/avr.cc, avr.md, avr-arch.h and avr-mcus.def
;;;; [GCC16] *(unverified)*.

(in-package :isa.avr)

(defmacro def-avr-gcc-models ((&key base-props base-rows soft-div soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows . extra) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             for sd = (if (member :soft-div extra) (getf extra :soft-div) soft-div)
             for sf = (if (member :soft-float extra) (getf extra :soft-float) soft-float)
             collect `(defarchcost ,name :isa :avr :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sd `(:soft-div ,sd))
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,(append base-rows delta-rows)))))

(def-avr-gcc-models
    (:base-props (:gcc-backend "avr" :word-bits 8 :gpr-regs 32 :vector-regs 0
                  :dispatch 1 :issue-width 1 :pipeline :in-order-2stage
                  :load-use-latency 2 :taken-branch-penalty 1 :mispredict 1
                  :has-hw-mul t :has-hw-div nil :has-fpu nil :soft-float t
                  :ports ("ALU" "MUL" "LSU" "BR"))
     :soft-div (600 1800)
     :soft-float (120 140 420 1400 450 1500 110 40)
     :base-rows
     (((:alu :shift :carry :bitmanip :fence :pause) 1 1 "ALU")
      (:select 3 3 3 "ALU") (:setcc 2 2 2 "ALU") ((:mov-f2i :mov-i2f) 4 4 4 "ALU")
      ((:mul :mulh) 2 2 "MUL") (:branch 2 2 "BR")
      ((:load :store :atomic :timestamp) 2 2 "LSU")
      (:bitcnt 16 16 12 :libgcc) (:bitdeposit 24 24 18 :libgcc) (:crc 20 20 14 :libgcc)))
  ;; Primary default AVR GCC model (unchanged costs)
  (avr-gcc t "avr5" "avr5" (:avr5 :movw :lpmx :mul :jmp-call :spm)
   "Atmel/Microchip 8-bit Harvard AVR (AVRe/AVR5) GCC cost model [GCC16] *(unverified)*"
   () ())
  ;; Classic AVR families without hardware MUL (avr2, avr25, avr3, avr31, avr35)
  (avr2-gcc nil "avr2" "avr2" (:avr2)
   "AVR avr2 classic 8 KiB core (no MOVW/MUL/JMP) GCC cost model [GCC16] *(unverified)*"
   (:has-hw-mul nil :ports ("ALU" "LSU" "BR"))
   (((:mul :mulh) 20 20 14 :libgcc) (:select 4 4 4 "ALU") ((:mov-f2i :mov-i2f) 6 6 6 "ALU"))
   :soft-float (125 220 440 1460 470 1560 115 42))
  (avr25-gcc nil "avr25" "avr25" (:avr25 :movw :lpmx :spm)
   "AVR avr25 tiny/classic <=8 KiB core (MOVW/LPMX, no MUL/JMP) GCC cost model [GCC16] *(unverified)*"
   (:has-hw-mul nil :ports ("ALU" "LSU" "BR"))
   (((:mul :mulh) 18 18 12 :libgcc))
   :soft-float (120 210 430 1430 460 1530 110 40))
  (avr3-gcc nil "avr3" "avr3" (:avr3 :jmp-call)
   "AVR avr3 classic 16-64 KiB core (JMP/CALL, no MOVW/MUL) GCC cost model [GCC16] *(unverified)*"
   (:has-hw-mul nil :taken-branch-penalty 2 :ports ("ALU" "LSU" "BR"))
   (((:mul :mulh) 20 20 14 :libgcc) (:branch 3 3 "BR") (:select 4 4 4 "ALU")
    ((:mov-f2i :mov-i2f) 6 6 6 "ALU"))
   :soft-float (125 220 440 1460 470 1560 115 42))
  (avr31-gcc nil "avr31" "avr31" (:avr31 :jmp-call :elpm :rampz)
   "AVR avr31 classic 128 KiB core (JMP/CALL/ELPM, no MOVW/MUL) GCC cost model [GCC16] *(unverified)*"
   (:has-hw-mul nil :taken-branch-penalty 2 :ports ("ALU" "LSU" "BR"))
   (((:mul :mulh) 20 20 14 :libgcc) (:branch 3 3 "BR") (:load 3 3 "LSU")
    (:select 4 4 4 "ALU") ((:mov-f2i :mov-i2f) 6 6 6 "ALU"))
   :soft-float (125 220 440 1460 470 1560 115 42))
  (avr35-gcc nil "avr35" "avr35" (:avr35 :movw :lpmx :jmp-call :spm)
   "AVR avr35 enhanced <=64 KiB core (MOVW/LPMX/JMP, no MUL) GCC cost model [GCC16] *(unverified)*"
   (:has-hw-mul nil :taken-branch-penalty 2 :ports ("ALU" "LSU" "BR"))
   (((:mul :mulh) 18 18 12 :libgcc) (:branch 3 3 "BR"))
   :soft-float (120 210 430 1430 460 1530 110 40))
  ;; Enhanced AVR families with 2-cycle hardware MUL (avr4, avr5, avr51, avr6)
  (avr4-gcc nil "avr4" "avr4" (:avr4 :movw :lpmx :mul :spm)
   "AVR avr4 enhanced <=8 KiB core (MOVW/LPMX/MUL, RJMP/RCALL) GCC cost model [GCC16] *(unverified)*"
   () ())
  (avr5-gcc nil "avr5" "avr5" (:avr5 :movw :lpmx :mul :jmp-call :spm)
   "AVR avr5 enhanced 16-64 KiB core (MOVW/LPMX/MUL/JMP) GCC cost model [GCC16] *(unverified)*"
   (:taken-branch-penalty 2) ((:branch 3 3 "BR")))
  (avr51-gcc nil "avr51" "avr51" (:avr51 :movw :lpmx :mul :jmp-call :elpm :elpmx :rampz :spm)
   "AVR avr51 enhanced 128 KiB core (MUL/JMP/ELPMX/RAMPZ) GCC cost model [GCC16] *(unverified)*"
   (:taken-branch-penalty 2) ((:branch 3 3 "BR") (:load 3 3 "LSU")))
  (avr6-gcc nil "avr6" "avr6" (:avr6 :movw :lpmx :mul :jmp-call :elpm :elpmx :eijmp-eicall :rampz :eind :spm)
   "AVR avr6 enhanced 256 KiB 22-bit PC core (MUL/ELPMX/EIJMP/EICALL) GCC cost model [GCC16] *(unverified)*"
   (:taken-branch-penalty 3 :mispredict 2 :pc-bits 22)
   ((:branch 4 4 "BR") (:load 3 3 "LSU")))
  ;; AVR XMEGA families (1-cycle RAM load/store, RMW atomics, hardware MUL)
  (avrxmega2-gcc nil "avrxmega2" "avrxmega2" (:xmega :movw :lpmx :mul :jmp-call :spm :rmw)
   "AVR avrxmega2 <=64 KiB flash/RAM XMEGA core (1-cycle RAM LD/ST, RMW) GCC cost model [GCC16] *(unverified)*"
   (:load-use-latency 1 :taken-branch-penalty 2)
   ((:load 1 1 "LSU") (:store 1 1 "LSU") (:branch 3 3 "BR")))
  (avrxmega3-gcc nil "avrxmega3" "avrxmega3" (:xmega :movw :lpmx :mul :jmp-call :spm :rmw :flash-in-ram)
   "AVR avrxmega3 <=64 KiB XMEGA with linear RAM-mapped flash GCC cost model [GCC16] *(unverified)*"
   (:load-use-latency 1 :taken-branch-penalty 2)
   ((:load 1 1 "LSU") (:store 1 1 "LSU") (:branch 3 3 "BR")))
  (avrxmega4-gcc nil "avrxmega4" "avrxmega4" (:xmega :movw :lpmx :mul :jmp-call :elpm :elpmx :rampz :spm :rmw)
   "AVR avrxmega4 >64 KiB flash / <=64 KiB RAM XMEGA core (ELPMX) GCC cost model [GCC16] *(unverified)*"
   (:load-use-latency 1 :taken-branch-penalty 2)
   ((:load 1 1 "LSU") (:store 1 1 "LSU") (:branch 3 3 "BR")))
  (avrxmega5-gcc nil "avrxmega5" "avrxmega5" (:xmega :movw :lpmx :mul :jmp-call :elpm :elpmx :rampz :rampxy :spm :rmw)
   "AVR avrxmega5 >64 KiB flash/RAM XMEGA core (ELPMX/RAMPD/RAMPX/RAMPY) GCC cost model [GCC16] *(unverified)*"
   (:load-use-latency 1 :taken-branch-penalty 2)
   ((:load 2 1 "LSU") (:store 2 1 "LSU") (:branch 3 3 "BR")))
  (avrxmega6-gcc nil "avrxmega6" "avrxmega6" (:xmega :movw :lpmx :mul :jmp-call :elpm :elpmx :eijmp-eicall :rampz :eind :spm :rmw)
   "AVR avrxmega6 >128 KiB flash / <=64 KiB RAM 22-bit PC XMEGA core (EIJMP) GCC cost model [GCC16] *(unverified)*"
   (:load-use-latency 1 :taken-branch-penalty 3 :mispredict 2 :pc-bits 22)
   ((:load 1 1 "LSU") (:store 1 1 "LSU") (:branch 4 4 "BR")))
  (avrxmega7-gcc nil "avrxmega7" "avrxmega7" (:xmega :movw :lpmx :mul :jmp-call :elpm :elpmx :eijmp-eicall :rampz :rampxy :eind :spm :rmw)
   "AVR avrxmega7 >128 KiB flash / >64 KiB RAM 22-bit PC XMEGA core GCC cost model [GCC16] *(unverified)*"
   (:load-use-latency 1 :taken-branch-penalty 3 :mispredict 2 :pc-bits 22)
   ((:load 2 1 "LSU") (:store 2 1 "LSU") (:branch 4 4 "BR")))
  ;; Reduced-core AVRtiny (16 GPRs r16..r31, linear flash at 0x4000, no MUL/MOVW)
  (avrtiny-gcc nil "avrtiny" "avrtiny" (:avrtiny :reduced-core :flash-in-ram)
   "AVR avrtiny (AVRrc) 16-GPR reduced core (no MUL/MOVW, 1-cycle LD) GCC cost model [GCC16] *(unverified)*"
   (:gpr-regs 16 :has-hw-mul nil :load-use-latency 1 :ports ("ALU" "LSU" "BR"))
   (((:mul :mulh) 24 24 18 :libgcc) (:load 1 1 "LSU") (:store 1 1 "LSU")
    (:select 4 4 4 "ALU") ((:mov-f2i :mov-i2f) 6 6 6 "ALU"))
   :soft-div (720 2200)
   :soft-float (150 260 520 1750 560 1850 135 48)))

(def-isa-cost-accessors avr :isas avr :default-model avr-gcc)
