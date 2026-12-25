;;;; abi.lisp - Texas Instruments TMS320C6000 (C6x) calling conventions (EABI and COFF).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [TIC6X-CPU]: dual 32-bit register files A0..A31 (side A) and B0..B31 (side B).
(defabi-isa c6x
  :gprs ("A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"
         "A16" "A17" "A18" "A19" "A20" "A21" "A22" "A23" "A24" "A25" "A26" "A27" "A28" "A29" "A30" "A31"
         "B0" "B1" "B2" "B3" "B4" "B5" "B6" "B7" "B8" "B9" "B10" "B11" "B12" "B13" "B14" "B15"
         "B16" "B17" "B18" "B19" "B20" "B21" "B22" "B23" "B24" "B25" "B26" "B27" "B28" "B29" "B30" "B31"))

;; TI C6000 ELF EABI (SPRAB89): arguments alternate A/B even registers (A4, B4, A6, B6, A8, B8,
;; A10, B10, A12, B12), A4/A5 return value, A3 struct-return pointer, B3 return address, B14 DP,
;; B15 SP (8-byte aligned), A15 FP, A10-A15 and B10-B15 callee-saved; ILP32 (32-bit long)
;; *(unverified: from memory)*.
(defabi c6x-eabi :isa c6x :ref "[TIC6X-EABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "B15" :grows :down :align 8 :red-zone 0
  :fp "A15" :fp-optional t :link "B3"
  :args (:int ("A4" "B4" "A6" "B6" "A8" "B8" "A10" "B10" "A12" "B12"))
  :results (:int ("A4" "A5"))
  :struct-result "A3"
  :callee-saved ("A10" "A11" "A12" "A13" "A14" "A15" "B10" "B11" "B12" "B13" "B14" "B15")
  :reserved ((:gp "B14"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; TI C6000 legacy COFF ABI: identical register usage to EABI, with 40-bit long stored in 8 bytes
;; *(unverified: from memory)*.
(defabi c6x-coff :isa c6x :ref "[TIC6X-EABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "B15" :grows :down :align 8 :red-zone 0
  :fp "A15" :fp-optional t :link "B3"
  :args (:int ("A4" "B4" "A6" "B6" "A8" "B8" "A10" "B10" "A12" "B12"))
  :results (:int ("A4" "A5"))
  :struct-result "A3"
  :callee-saved ("A10" "A11" "A12" "A13" "A14" "A15" "B10" "B11" "B12" "B13" "B14" "B15")
  :reserved ((:gp "B14"))
  :c-model (:char-signed t :long 8 :ldouble 8 :max-align 8)
  :object-model nil)
