;;;; abi.lisp - C-SKY / T-Head calling conventions (ABIv2 soft/hard-float and ABIv1).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [CSKY-ABI]: 32 32-bit GPRs R0..R31 (ABIv2: R14=SP, R15=LR; ABIv1: R0..R15 with R0=SP, R15=LR).
(defabi-isa csky
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; C-SKY ABIv2 soft-float ABI (CK8xx): R0-R3 arguments, R0-R1 return value, R4-R11, R16-R17 and
;; R26-R30 callee-saved, R8 optional FP, R14 SP (8-byte aligned), R15 LR, R31 TLS pointer;
;; unsigned char *(unverified: from memory)*.
(defabi csky-abiv2 :isa csky :ref "[CSKY-ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "R14" :grows :down :align 8 :red-zone 0
  :fp "R8" :fp-optional t :link "R15"
  :args (:int ("R0" "R1" "R2" "R3"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R16" "R17" "R26" "R27" "R28" "R29" "R30")
  :reserved ((:tls "R31"))
  :c-model (:char-signed nil :ldouble 8 :max-align 8)
  :object-model nil)

;; C-SKY ABIv2 hard-float ABI (CK8xx FPU): adds VR0-VR3 float arguments and VR0 float result
;; *(unverified: from memory)*.
(defabi csky-abiv2-hf :isa csky :ref "[CSKY-ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "R14" :grows :down :align 8 :red-zone 0
  :fp "R8" :fp-optional t :link "R15"
  :args (:int ("R0" "R1" "R2" "R3") :float ("VR0" "VR1" "VR2" "VR3"))
  :results (:int ("R0" "R1") :float ("VR0"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R16" "R17" "R26" "R27" "R28" "R29" "R30")
  :reserved ((:tls "R31"))
  :c-model (:char-signed nil :ldouble 8 :max-align 8)
  :object-model nil)

;; C-SKY ABIv1 (CK610 / M-CORE lineage): R0 SP (4-byte aligned), R2-R7 arguments, R2-R3 return
;; value, R8-R14 callee-saved, R8 optional FP, R15 LR *(unverified: from memory)*.
(defabi csky-abiv1 :isa csky :ref "[CSKY-ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R0" :grows :down :align 4 :red-zone 0
  :fp "R8" :fp-optional t :link "R15"
  :args (:int ("R2" "R3" "R4" "R5" "R6" "R7"))
  :results (:int ("R2" "R3"))
  :callee-saved ("R8" "R9" "R10" "R11" "R12" "R13" "R14")
  :reserved ()
  :c-model (:char-signed nil :ldouble 8 :max-align 4)
  :object-model nil)
