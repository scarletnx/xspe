;;;; abi.lisp - Fujitsu FR-V calling conventions (ELF and Linux FDPIC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [FRVARCH]: 64 32-bit GPRs GR0..GR63 (GR0 hardwired zero, GR1=SP, GR2=FP); LR is SPR #x110.
(defabi-isa-numbered frv "GR" 64)

;; Fujitsu FR-V Embedded / SVR4 ABI: GR8-GR13 arguments, GR8-GR9 return value, GR3 struct-return
;; pointer, GR1 SP (8-byte aligned), GR2 optional FP, GR16 GP/SDA, GR29 TLS, GR17-GR28, GR30-GR31
;; and GR48-GR63 callee-saved, dedicated LR link register *(unverified: from memory)*.
(defabi frv-elf :isa frv :ref "[FRVARCH] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "GR1" :grows :down :align 8 :red-zone 0
  :fp "GR2" :fp-optional t :link :lr
  :args (:int ("GR8" "GR9" "GR10" "GR11" "GR12" "GR13"))
  :results (:int ("GR8" "GR9"))
  :struct-result "GR3"
  :callee-saved ("GR17" "GR18" "GR19" "GR20" "GR21" "GR22" "GR23" "GR24" "GR25" "GR26" "GR27" "GR28"
                 "GR30" "GR31" "GR48" "GR49" "GR50" "GR51" "GR52" "GR53" "GR54" "GR55" "GR56" "GR57"
                 "GR58" "GR59" "GR60" "GR61" "GR62" "GR63")
  :reserved ((:zero "GR0") (:gp "GR16") (:tls "GR29"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; Fujitsu FR-V Linux FDPIC ABI: GR15 holds the FDPIC GOT pointer across calls
;; *(unverified: from memory)*.
(defabi frv-fdpic :isa frv :ref "[FRVARCH] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "GR1" :grows :down :align 8 :red-zone 0
  :fp "GR2" :fp-optional t :link :lr
  :args (:int ("GR8" "GR9" "GR10" "GR11" "GR12" "GR13"))
  :results (:int ("GR8" "GR9"))
  :struct-result "GR3"
  :callee-saved ("GR16" "GR17" "GR18" "GR19" "GR20" "GR21" "GR22" "GR23" "GR24" "GR25" "GR26" "GR27"
                 "GR28" "GR30" "GR31" "GR48" "GR49" "GR50" "GR51" "GR52" "GR53" "GR54" "GR55" "GR56"
                 "GR57" "GR58" "GR59" "GR60" "GR61" "GR62" "GR63")
  :reserved ((:zero "GR0") (:gp "GR15") (:tls "GR29"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
