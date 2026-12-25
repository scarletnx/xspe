;;;; abi.lisp - Analog Devices Blackfin calling conventions (ELF and Linux FDPIC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [BFINPRM]: R0..R7 data registers, P0..P5 pointer registers, SP (P6), FP (P7); DWARF 0..15.
(defabi-isa bfin
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "P0" "P1" "P2" "P3" "P4" "P5" "SP" "FP")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "P0" "P1" "P2" "P3" "P4" "P5" "SP" "FP"))

;; Blackfin VisualDSP++ / GCC ELF ABI: R0-R2 arguments with 12-byte caller-allocated spill area,
;; R0-R1 return value, R4-R7 and P3-P5 and FP callee-saved, SP (P6) 4-byte aligned, RETS link
;; register *(unverified: from memory)*.
(defabi bfin-elf :isa bfin :ref "[BFINPRM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 12)
  :word-bits 32
  :sp "SP" :grows :down :align 4 :red-zone 0
  :fp "FP" :fp-optional t :link :rets
  :args (:int ("R0" "R1" "R2"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R4" "R5" "R6" "R7" "P3" "P4" "P5" "FP")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)

;; Blackfin Linux FDPIC ELF ABI: reserves P3 for the FDPIC GOT / function-descriptor base pointer
;; *(unverified: from memory)*.
(defabi bfin-fdpic :isa bfin :ref "[BFINPRM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 12)
  :word-bits 32
  :sp "SP" :grows :down :align 4 :red-zone 0
  :fp "FP" :fp-optional t :link :rets
  :args (:int ("R0" "R1" "R2"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R4" "R5" "R6" "R7" "P4" "P5" "FP")
  :reserved ((:gp "P3"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
