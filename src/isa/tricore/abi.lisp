;;;; abi.lisp - Infineon TriCore EABI calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Split data (D0-D15) and address (A0-A15) register files
(defabi-isa tricore
  :gprs ("D0" "D1" "D2" "D3" "D4" "D5" "D6" "D7" "D8" "D9" "D10" "D11" "D12" "D13" "D14" "D15"
         "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15")
  :dwarf ("D0" "D1" "D2" "D3" "D4" "D5" "D6" "D7" "D8" "D9" "D10" "D11" "D12" "D13" "D14" "D15"
          "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"))

;; [TCEABI] 2.2: A10 SP (8-byte aligned, grows down), A11 return address, A14 optional FP. By class, each
;; with its own counter: an argument of up to 32 bits that is not a pointer takes the next of D4-D7, a 64-bit
;; one E4 or E6 (a data register left out before it goes to a later 32-bit argument), a pointer the next of
;; A4-A7; a struct of up to 64 bits is a data value, a larger one goes by address. The rest, and all variable
;; arguments, are on the stack from SP + 0. Results: D2, E2 or, for a pointer, A2; a struct of over 64 bits
;; at the address the caller gives in A4. CALL saves the upper context, D8-D15 and A10-A15, in a CSA and RET
;; restores it. A0 and A1 are the small and literal data pointers, A8 and A9 the system's.
;;
;; DEFABI has no class for pointers: :args and :results here are the data registers, and a pointer's place
;; (A4-A7, A2) is not described to their readers. A list with both files would put a fifth integer in A4 and
;; a first pointer in D4.
(defabi tricore-eabi :isa tricore :ref "[TCEABI]"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :u64-arg-align t
  :sp "A10" :grows :down :align 8 :red-zone 0
  :fp "A14" :fp-optional t :link "A11"
  :args (:int ("D4" "D5" "D6" "D7"))
  :results (:int ("D2" "D3"))
  :struct-result "A4"
  :callee-saved ("D8" "D9" "D10" "D11" "D12" "D13" "D14" "D15" "A12" "A13" "A14" "A15")
  :reserved ((:sda "A0") (:sda2 "A1") (:platform "A8") (:platform "A9"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
