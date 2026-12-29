;;;; abi.lisp - C-SKY / T-Head calling conventions (ABIv2 soft/hard-float and ABIv1).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [CSKY-ABI, Tables 4.10 and 4.11]: DWARF numbers 0-31 are R0..R31 (R0..R15 for ABIv1). 32 32-bit GPRs R0..R31 (ABIv2: R14=SP, R15=LR; ABIv1: R0..R15 with R0=SP, R15=LR).
(defabi-isa csky
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; C-SKY ABIv2 soft-float ABI (CK8xx) [CSKY-ABI, Table 2.4 and 2.2.2 to 2.2.3]: R0-R3 arguments, R0-R1 return
;; value, R4-R11 and R16-R17 callee-saved, R14 SP (a multiple of 8; GCC keeps 4 only), R15 LR. R26 is the linker's,
;; R27 the assembler's, R28 the data section base or the GOT's address, R29 the text section base, R30 the handler
;; base and R31 the TLS pointer: all reserved. A 64-bit argument begins in any register and may be split with the
;; stack. char is unsigned (Table 2.2). GCC aligns nothing to more than 4 bytes [CSKY-GCC, BIGGEST_ALIGNMENT],
;; as the text on long long says and Table 2.2 does not. R8 is GCC's frame pointer; the manual names none.
(defabi csky-abiv2 :isa csky :ref "[CSKY-ABI] [CSKY-GCC]"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R14" :grows :down :align 8 :red-zone 0
  :fp "R8" :fp-optional t :link "R15"
  :args (:int ("R0" "R1" "R2" "R3"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R16" "R17")
  :reserved ((:veneer "R26") (:assembler "R27") (:gp "R28") (:platform "R29") (:platform "R30") (:tls "R31"))
  :c-model (:char-signed nil :ldouble 8 :max-align 4)
  :object-model nil)

;; C-SKY ABIv2 hard-float ABI (-mfloat-abi=hard): a float or a double has one of VR0-VR3 and is returned in VR0; a
;; variadic call passes them in the general registers [CSKY-GCC, csky_function_arg]. The manual's Table 2.5
;; preserves FR8-FR15, but GCC clobbers all of them (CALL_REALLY_USED_REGISTERS), so none is declared preserved.
(defabi csky-abiv2-hf :isa csky :ref "[CSKY-ABI] [CSKY-GCC]"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :float-bits 64
  :hook-layout (:variadic-soft-float t)
  :sp "R14" :grows :down :align 8 :red-zone 0
  :fp "R8" :fp-optional t :link "R15"
  :args (:int ("R0" "R1" "R2" "R3") :float ("VR0" "VR1" "VR2" "VR3"))
  :results (:int ("R0" "R1") :float ("VR0"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R16" "R17")
  :reserved ((:veneer "R26") (:assembler "R27") (:gp "R28") (:platform "R29") (:platform "R30") (:tls "R31"))
  :c-model (:char-signed nil :ldouble 8 :max-align 4)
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
