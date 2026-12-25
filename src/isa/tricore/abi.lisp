;;;; abi.lisp - Infineon TriCore EABI calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Split data (D0-D15) and address (A0-A15) register files
(defabi-isa tricore
  :gprs ("D0" "D1" "D2" "D3" "D4" "D5" "D6" "D7" "D8" "D9" "D10" "D11" "D12" "D13" "D14" "D15"
         "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15")
  :dwarf ("D0" "D1" "D2" "D3" "D4" "D5" "D6" "D7" "D8" "D9" "D10" "D11" "D12" "D13" "D14" "D15"
          "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"))

;; Infineon TriCore EABI: A10 SP (8-byte aligned, grows down), A11 return address, A14 optional FP,
;; D4-D7 non-pointer args, A4-A7 pointer args, D2/D3 data return, A2/A3 pointer return, upper
;; context D8-D15 / A10-A15 saved automatically by hardware CSA on CALL/RET, A0/A1 small-data
;; pointers, A8/A9 global system pointers, signed char, 4-byte max struct alignment.
(defabi tricore-eabi :isa tricore :ref "[TCEABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "A10" :grows :down :align 8 :red-zone 0
  :fp "A14" :fp-optional t :link "A11"
  :args (:int ("D4" "D5" "D6" "D7" "A4" "A5" "A6" "A7"))
  :results (:int ("D2" "D3" "A2" "A3"))
  :callee-saved ("D8" "D9" "D10" "D11" "D12" "D13" "D14" "D15" "A12" "A13" "A14" "A15")
  :reserved ((:sda "A0") (:sda2 "A1") (:platform "A8") (:platform "A9"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
