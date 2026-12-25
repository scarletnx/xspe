;;;; abi.lisp - additional PowerPC calling conventions (SVR4 32-bit, Darwin 32/64-bit, AIX 32/64-bit).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFABI-ISA ppc and DEFABIs ppc32-eabi, ppc64-elf, ppc64-elfv2 live in src/core/abi.lisp.

(in-package :core)

;; 32-bit PowerPC System V (SVR4 / Linux ELF) ABI: 16-byte stack alignment, R1 SP, R31 optional FP,
;; LR link, R3-R10 int args, F1-F8 float args, V2-V13 AltiVec args, R3/R3:R4 int result, F1 float
;; result, R14-R31 callee-saved, R2 TLS thread pointer (Linux SVR4), R13 SDA base.
(defabi ppc32-sysv :isa ppc :ref "[PPCSVR4] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 8 :param-save 0 :lr-caller-off 4)
  :u64-arg-align t
  :hook-layout (:int-tag :r :float-tag :f)
  :word-bits 32
  :sp "R1" :grows :down :align 16 :red-zone 0
  :fp "R31" :fp-optional t :link :lr
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10")
         :float ("F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8")
         :vec ("V2" "V3" "V4" "V5" "V6" "V7" "V8" "V9" "V10" "V11" "V12" "V13"))
  :results (:int ("R3" "R4") :float ("F1") :vec ("V2"))
  :callee-saved ("R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28"
                 "R29" "R30" "R31")
  :reserved ((:tls "R2") (:sda "R13"))
  :c-model (:char-signed nil :ldouble 16 :max-align 16)
  :object-model nil)

;; 32-bit PowerPC Darwin / Mac OS X Mach-O ABI: R1 SP (16-byte aligned, 224-byte red zone),
;; 24-byte linkage area (LR at caller SP+8) + 32-byte min param save, R3-R10 int args, F1-F13 float
;; args, V2-V13 AltiVec args, R13-R31 callee-saved (R2 volatile scratch), signed char.
(defabi ppc32-darwin :isa ppc :ref "[PPCDARWIN] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 24 :param-save 32 :lr-caller-off 8)
  :word-bits 32
  :sp "R1" :grows :down :align 16 :red-zone 224
  :fp "R30" :fp-optional t :link :lr
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10")
         :float ("F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8" "F9" "F10" "F11" "F12" "F13")
         :vec ("V2" "V3" "V4" "V5" "V6" "V7" "V8" "V9" "V10" "V11" "V12" "V13"))
  :results (:int ("R3" "R4") :float ("F1") :vec ("V2"))
  :callee-saved ("R13" "R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27"
                 "R28" "R29" "R30" "R31")
  :reserved ()
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; 64-bit PowerPC Darwin / Mac OS X Mach-O ABI: R1 SP (16-byte aligned, 288-byte red zone),
;; 48-byte linkage area (LR at caller SP+16) + 64-byte min param save, R3-R10 int args, F1-F13
;; float args, V2-V13 AltiVec args, R13-R31 callee-saved (R2 volatile scratch), signed char.
(defabi ppc64-darwin :isa ppc :ref "[PPCDARWIN] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 48 :param-save 64 :lr-caller-off 16)
  :word-bits 64
  :sp "R1" :grows :down :align 16 :red-zone 288
  :fp "R30" :fp-optional t :link :lr
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10")
         :float ("F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8" "F9" "F10" "F11" "F12" "F13")
         :vec ("V2" "V3" "V4" "V5" "V6" "V7" "V8" "V9" "V10" "V11" "V12" "V13"))
  :results (:int ("R3") :float ("F1") :vec ("V2"))
  :callee-saved ("R13" "R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27"
                 "R28" "R29" "R30" "R31")
  :reserved ()
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; 32-bit PowerPC AIX XCOFF linkage convention (with C data model for xcc; distinct from
;; src/os/aix/abi.lisp's aix-ppc32): unsigned char, 8-byte default long double, R2 TOC,
;; 220-byte red zone, 24-byte linkage area (LR at SP+8, TOC at SP+20).
(defabi ppc32-aix :isa ppc :ref "[AIXLINK]"
  :unwind :flag
  :frame (:linkage 24 :param-save 32 :lr-caller-off 8 :toc-save 20)
  :word-bits 32
  :sp "R1" :grows :down :align 16 :red-zone 220
  :fp "R31" :fp-optional t :link :lr
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10")
         :float ("F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8" "F9" "F10" "F11" "F12" "F13"))
  :results (:int ("R3" "R4") :float ("F1"))
  :callee-saved ("R13" "R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27"
                 "R28" "R29" "R30" "R31")
  :reserved ((:toc "R2"))
  :c-model (:char-signed nil :ldouble 8 :max-align 8)
  :object-model nil)

;; 64-bit PowerPC AIX XCOFF linkage convention (with C data model for xcc; distinct from
;; src/os/aix/abi.lisp's aix-ppc64): unsigned char, 8-byte default long double, R2 TOC,
;; R13 reserved thread pointer, 288-byte red zone, 48-byte linkage area.
(defabi ppc64-aix :isa ppc :ref "[AIXLINK]"
  :unwind :flag
  :frame (:linkage 48 :param-save 64 :lr-caller-off 16 :toc-save 40)
  :word-bits 64
  :sp "R1" :grows :down :align 16 :red-zone 288
  :fp "R31" :fp-optional t :link :lr
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10")
         :float ("F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8" "F9" "F10" "F11" "F12" "F13"))
  :results (:int ("R3") :float ("F1"))
  :callee-saved ("R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28"
                 "R29" "R30" "R31")
  :reserved ((:toc "R2") (:platform "R13"))
  :c-model (:char-signed nil :ldouble 8 :max-align 8)
  :object-model nil)
