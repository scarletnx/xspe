;;;; abi.lisp - Alpha AXP calling conventions (System V / Linux, Tru64 OSF/1, Windows NT).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [AAH] 2.2: 32 64-bit integer registers R0..R31 (R31 hardwired zero); DWARF 0..31 = R0..R31.
(defabi-isa alpha
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; Alpha System V / Linux / BSD ELF64 calling convention (based on Compaq Alpha Calling Standard):
;; R16-R21 int args, F16-F21 float args, R0 int result, F0/F1 float result, R26 RA, R27 PV, R28 AT,
;; R29 GP, R30 SP (16-byte aligned), R15 optional FP, R9-R15 callee-saved; LP64, 16-byte IEEE quad
;; long double on modern glibc/ELF64 *(unverified: from memory)*.
(defabi alpha-sysv :isa alpha :ref "[ALPHACALL] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :sp "R30" :grows :down :align 16 :red-zone 0
  :fp "R15" :fp-optional t :link "R26"
  :args (:int ("R16" "R17" "R18" "R19" "R20" "R21")
         :float ("F16" "F17" "F18" "F19" "F20" "F21"))
  :results (:int ("R0") :float ("F0" "F1"))
  :callee-saved ("R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :reserved ((:zero "R31") (:gp "R29") (:assembler "R28") (:pv "R27"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; Digital UNIX / Tru64 UNIX / OSF/1 Calling Standard for Alpha Systems: ECOFF/LP64 with 8-byte
;; long double (IEEE double) *(unverified: from memory)*.
(defabi alpha-osf :isa alpha :ref "[ALPHACALL] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :sp "R30" :grows :down :align 16 :red-zone 0
  :fp "R15" :fp-optional t :link "R26"
  :args (:int ("R16" "R17" "R18" "R19" "R20" "R21")
         :float ("F16" "F17" "F18" "F19" "F20" "F21"))
  :results (:int ("R0") :float ("F0" "F1"))
  :callee-saved ("R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :reserved ((:zero "R31") (:gp "R29") (:assembler "R28") (:pv "R27"))
  :c-model (:char-signed t :ldouble 8 :max-align 16)
  :object-model nil)

;; Windows NT on Alpha AXP: 64-bit registers with ILP32 data model (32-bit pointers and long,
;; 8-byte long double), 16-byte stack alignment *(unverified: from memory)*.
(defabi alpha-winnt :isa alpha :ref "[ALPHACALL] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :sp "R30" :grows :down :align 16 :red-zone 0
  :fp "R15" :fp-optional t :link "R26"
  :args (:int ("R16" "R17" "R18" "R19" "R20" "R21")
         :float ("F16" "F17" "F18" "F19" "F20" "F21"))
  :results (:int ("R0") :float ("F0"))
  :callee-saved ("R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :reserved ((:zero "R31") (:gp "R29") (:assembler "R28") (:pv "R27"))
  :c-model (:char-signed t :long 4 :ptr 4 :ldouble 8 :max-align 8)
  :object-model nil)
