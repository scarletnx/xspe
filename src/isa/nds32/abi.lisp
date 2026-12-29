;;;; abi.lisp - Andes NDS32 (AndeStar V3) calling conventions (ABIv2 soft-float and hard-float).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [GCC-NDS32] REGISTER_NAMES: 32 32-bit GPRs R0..R31 (R15=TA, R25=TP, R26-R27=kernel, R28=FP, R29=GP, R30=LP, R31=SP).
(defabi-isa nds32
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; The conventions are GCC's ([GCC-NDS32]). R0 to R5 take the first six words of the arguments
;; (NDS32_MAX_GPR_REGS_FOR_ARGS), one aligned to 8 bytes from an even register on; without hard
;; floats an argument may be split between R5 and the stack. A result is in R0, R1; one of more
;; than 8 bytes with no machine mode is in memory (nds32_return_in_memory), its address the hidden
;; first argument. R6 to R14, R28 (FP) and R30 (LP) are the callee's; R15, R24 to R27, R29 and R31
;; are fixed (FIXED_REGISTERS; R25 is the thread pointer of the Linux target). STACK_BOUNDARY and
;; BIGGEST_ALIGNMENT are 64 bits, char is signed, wchar_t unsigned int.

;; ABI 2 (-mabi=2): floats go as integers.
(defabi nds32-elf :isa nds32 :ref "[GCC-NDS32]"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "R31" :grows :down :align 8 :red-zone 0
  :fp "R28" :fp-optional t :link "R30"
  :args (:int ("R0" "R1" "R2" "R3" "R4" "R5"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R28")
  :reserved ((:assembler "R15") (:platform "R24") (:tls "R25") (:kernel "R26") (:kernel "R27") (:gp "R29"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; ABI 2fp+ (-mabi=2fp+): named floats and doubles go in FS0 to FS5, counted apart from the
;; GPRs, a double in an even pair (FD0 to FD2); a float result in FS0, a double in FD0. An
;; argument is wholly in registers or on the stack, a variadic function's unnamed ones on the
;; stack (nds32_function_arg). FS6 to FS21 and FS48 to FS63 (FD24 to FD31) are the callee's
;; (nds32_conditional_register_usage).
(defabi nds32-hf :isa nds32 :ref "[GCC-NDS32]"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :float-bits 32
  :sp "R31" :grows :down :align 8 :red-zone 0
  :fp "R28" :fp-optional t :link "R30"
  :args (:int ("R0" "R1" "R2" "R3" "R4" "R5")
         :float ("FS0" "FS1" "FS2" "FS3" "FS4" "FS5"))
  :results (:int ("R0" "R1") :float ("FS0" "FS1"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R28"
                 "FS6" "FS7" "FS8" "FS9" "FS10" "FS11" "FS12" "FS13"
                 "FS14" "FS15" "FS16" "FS17" "FS18" "FS19" "FS20" "FS21"
                 "FS48" "FS49" "FS50" "FS51" "FS52" "FS53" "FS54" "FS55"
                 "FS56" "FS57" "FS58" "FS59" "FS60" "FS61" "FS62" "FS63")
  :reserved ((:assembler "R15") (:platform "R24") (:tls "R25") (:kernel "R26") (:kernel "R27") (:gp "R29"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
