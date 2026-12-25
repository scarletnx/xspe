;;;; abi.lisp - AMD Am29000 (Am29k) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Architectural 8-bit register encoding: 0..127 = global GR0..GR127, 128..255 = local LR0..LR127.
(defabi-isa amd29k
  :gprs ("GR0" "GR1" "GR2" "GR3" "GR4" "GR5" "GR6" "GR7" "GR8" "GR9" "GR10" "GR11" "GR12" "GR13" "GR14" "GR15"
         "GR16" "GR17" "GR18" "GR19" "GR20" "GR21" "GR22" "GR23" "GR24" "GR25" "GR26" "GR27" "GR28" "GR29" "GR30" "GR31"
         "GR32" "GR33" "GR34" "GR35" "GR36" "GR37" "GR38" "GR39" "GR40" "GR41" "GR42" "GR43" "GR44" "GR45" "GR46" "GR47"
         "GR48" "GR49" "GR50" "GR51" "GR52" "GR53" "GR54" "GR55" "GR56" "GR57" "GR58" "GR59" "GR60" "GR61" "GR62" "GR63"
         "GR64" "GR65" "GR66" "GR67" "GR68" "GR69" "GR70" "GR71" "GR72" "GR73" "GR74" "GR75" "GR76" "GR77" "GR78" "GR79"
         "GR80" "GR81" "GR82" "GR83" "GR84" "GR85" "GR86" "GR87" "GR88" "GR89" "GR90" "GR91" "GR92" "GR93" "GR94" "GR95"
         "GR96" "GR97" "GR98" "GR99" "GR100" "GR101" "GR102" "GR103" "GR104" "GR105" "GR106" "GR107" "GR108" "GR109" "GR110" "GR111"
         "GR112" "GR113" "GR114" "GR115" "GR116" "GR117" "GR118" "GR119" "GR120" "GR121" "GR122" "GR123" "GR124" "GR125" "GR126" "GR127"
         "LR0" "LR1" "LR2" "LR3" "LR4" "LR5" "LR6" "LR7" "LR8" "LR9" "LR10" "LR11" "LR12" "LR13" "LR14" "LR15"
         "LR16" "LR17" "LR18" "LR19" "LR20" "LR21" "LR22" "LR23" "LR24" "LR25" "LR26" "LR27" "LR28" "LR29" "LR30" "LR31"
         "LR32" "LR33" "LR34" "LR35" "LR36" "LR37" "LR38" "LR39" "LR40" "LR41" "LR42" "LR43" "LR44" "LR45" "LR46" "LR47"
         "LR48" "LR49" "LR50" "LR51" "LR52" "LR53" "LR54" "LR55" "LR56" "LR57" "LR58" "LR59" "LR60" "LR61" "LR62" "LR63"
         "LR64" "LR65" "LR66" "LR67" "LR68" "LR69" "LR70" "LR71" "LR72" "LR73" "LR74" "LR75" "LR76" "LR77" "LR78" "LR79"
         "LR80" "LR81" "LR82" "LR83" "LR84" "LR85" "LR86" "LR87" "LR88" "LR89" "LR90" "LR91" "LR92" "LR93" "LR94" "LR95"
         "LR96" "LR97" "LR98" "LR99" "LR100" "LR101" "LR102" "LR103" "LR104" "LR105" "LR106" "LR107" "LR108" "LR109" "LR110" "LR111"
         "LR112" "LR113" "LR114" "LR115" "LR116" "LR117" "LR118" "LR119" "LR120" "LR121" "LR122" "LR123" "LR124" "LR125" "LR126" "LR127"))

;; AMD Am29000 Calling Convention (MetaWare / GCC a29k): dual stack model with register stack
;; pointer GR1 and memory stack pointer GR125; LR0 holds return address, LR1 holds previous GR1
;; (frame link), LR2..LR17 carry up to 16 arguments, GR96..GR99 return results, GR126/GR127 hold
;; spill/fill bounds *(unverified: from memory)*.
(defabi amd29k-abi :isa amd29k :ref "[A29KABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "GR125" :grows :down :align 4 :red-zone 0
  :fp "LR1" :fp-optional nil :link "LR0"
  :args (:int ("LR2" "LR3" "LR4" "LR5" "LR6" "LR7" "LR8" "LR9"
               "LR10" "LR11" "LR12" "LR13" "LR14" "LR15" "LR16" "LR17"))
  :results (:int ("GR96" "GR97" "GR98" "GR99"))
  :callee-saved ("LR1")
  :reserved ((:rsp "GR1") (:sp-limit "GR126") (:sp-fill "GR127"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
