;;;; abi.lisp - additional SuperH ELF calling conventions (big-endian SH-4, SH-2, SH-2A).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFABI-ISA sh and DEFABI sh-elf (little-endian SH-4) live in src/core/abi.lisp.

(in-package :core)

;; SuperH SH-4 big-endian ELF (GCC / Renesas): R15 SP (4-byte aligned), R14 optional FP, PR link,
;; R4-R7 int args, FR4-FR11 single-precision float args (DR4/DR6/DR8/DR10 doubles), R0/R0:R1 int
;; result, FR0/FR0:FR1 float result, R8-R14 callee-saved.
(defabi sh4-elf-be :isa sh :ref "[SH4SM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align nil
  :hook-layout (:int-tag :r :float-tag :s :double-tag :d :float-mode :paired)
  :word-bits 32
  :float-bits 32
  :sp "R15" :grows :down :align 4 :red-zone 0
  :fp "R14" :fp-optional t :link :pr
  :args (:int ("R4" "R5" "R6" "R7")
         :float ("FR4" "FR5" "FR6" "FR7" "FR8" "FR9" "FR10" "FR11"))
  :results (:int ("R0" "R1") :float ("FR0" "FR1"))
  :callee-saved ("R8" "R9" "R10" "R11" "R12" "R13" "R14")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)

;; SuperH SH-2 big-endian ELF (Sega Saturn / embedded SH-2, soft-float: no hardware FPU).
(defabi sh2-elf-be :isa sh :ref "[SH1SH2PM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align nil
  :word-bits 32
  :sp "R15" :grows :down :align 4 :red-zone 0
  :fp "R14" :fp-optional t :link :pr
  :args (:int ("R4" "R5" "R6" "R7"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R8" "R9" "R10" "R11" "R12" "R13" "R14")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)

;; SuperH SH-2A big-endian ELF (SH-2A with optional FPU: R4-R7 int args, FR4-FR11 float args).
(defabi sh2a-elf-be :isa sh :ref "[SH2ASM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align nil
  :hook-layout (:int-tag :r :float-tag :s :double-tag :d :float-mode :paired)
  :word-bits 32
  :float-bits 32
  :sp "R15" :grows :down :align 4 :red-zone 0
  :fp "R14" :fp-optional t :link :pr
  :args (:int ("R4" "R5" "R6" "R7")
         :float ("FR4" "FR5" "FR6" "FR7" "FR8" "FR9" "FR10" "FR11"))
  :results (:int ("R0" "R1") :float ("FR0" "FR1"))
  :callee-saved ("R8" "R9" "R10" "R11" "R12" "R13" "R14")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
