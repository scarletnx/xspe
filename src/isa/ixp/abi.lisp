;;;; abi.lisp - Intel IXP2400/IXP2800 Microengine v2 C calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Dual-bank per-context 32-bit GPRs: A0-A15 (bank A) and B0-B15 (bank B).
(defabi-isa ixp
  :gprs ("A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"
         "B0" "B1" "B2" "B3" "B4" "B5" "B6" "B7" "B8" "B9" "B10" "B11" "B12" "B13" "B14" "B15"))

;; Intel IXP2xxx Microengine C Compiler ABI ([IXP-ME-C] *(unverified: from memory)*):
;; 32-bit big-endian ILP32; B15 software stack pointer in local memory (4-byte aligned),
;; B14 return address, B13 optional frame pointer; arguments in A0-A3 and B0-B3; results in A0-A1;
;; A8-A15 and B8-B13 callee-saved.
(defabi ixp-mec :isa ixp :ref "[IXP-ME-C] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 32
  :sp "B15" :grows :down :align 4 :red-zone 0
  :fp "B13" :fp-optional t :link "B14"
  :args (:int ("A0" "A1" "A2" "A3" "B0" "B1" "B2" "B3"))
  :results (:int ("A0" "A1"))
  :callee-saved ("A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"
                 "B8" "B9" "B10" "B11" "B12" "B13")
  :reserved ()
  :c-model (:short 2 :int 4 :long 4 :llong 8 :ptr 4 :ldouble 8 :max-align 4 :char-signed t)
  :object-model nil)
