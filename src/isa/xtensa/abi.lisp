;;;; abi.lisp - Cadence Tensilica Xtensa Windowed and Call0 calling conventions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa xtensa
  :gprs ("A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15")
  :dwarf ("A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"))

;; Xtensa Windowed Register ABI (callee view after ENTRY): A1 SP (16-byte aligned, 16-byte base
;; save area), A0 return address, A7 optional FP, A2-A7 arguments (outgoing A6-A11/A10-A15 before
;; CALL4/CALL8), A2-A5 return value, hardware window rotation preserves caller's registers,
;; unsigned char, 8-byte double/long double.
(defabi xtensa-windowed :isa xtensa :ref "[XTISA] / [XTENSAABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 16 :param-save 0)
  :word-bits 32
  :sp "A1" :grows :down :align 16 :red-zone 0
  :fp "A7" :fp-optional t :link "A0"
  :args (:int ("A2" "A3" "A4" "A5" "A6" "A7"))
  :results (:int ("A2" "A3" "A4" "A5"))
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed nil :ldouble 8 :max-align 8)
  :object-model nil)

;; Xtensa Call0 ABI (no Windowed Register Option, e.g. LX106 / ESP8266): A1 SP (16-byte aligned),
;; A0 return address (CALL0/CALLX0), A15 optional FP, A2-A7 arguments, A2-A5 return value,
;; A12-A15 callee-saved, unsigned char, 8-byte double/long double.
(defabi xtensa-call0 :isa xtensa :ref "[XTISA] / [XTENSAABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "A1" :grows :down :align 16 :red-zone 0
  :fp "A15" :fp-optional t :link "A0"
  :args (:int ("A2" "A3" "A4" "A5" "A6" "A7"))
  :results (:int ("A2" "A3" "A4" "A5"))
  :callee-saved ("A12" "A13" "A14" "A15")
  :reserved ()
  :c-model (:char-signed nil :ldouble 8 :max-align 8)
  :object-model nil)
