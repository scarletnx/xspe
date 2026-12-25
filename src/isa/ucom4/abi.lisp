;;;; abi.lisp - NEC uCOM-4 (uPD546/552/553) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 4-bit accumulator ACC, data pointer pair DPL/DPH, and uCOM-43 RAM registers X, Y, R, S, W, Z, F.
(defabi-isa ucom4
  :gprs ("ACC" "DPL" "DPH" "X" "Y" "R" "S" "W" "Z" "F"))

;; Automatic assignment for NEC uCOM-4 (4-bit native ALU with virtual 8-bit char for C23
;; compliance, little-endian, 16-bit int/ptr, 3-level hardware return stack).
(defabi-auto ucom4-auto :isa ucom4 :ref "[UCOM4-UM] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 1
  :sp "DPL"
  :fp "DPH"
  :link :stack
  :c-model (:char-bits 8 :short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil))
