;;;; abi.lisp - Transmeta Crusoe VLIW automatic calling convention (no published native C ABI).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [BF-INSIDE]: 64 32-bit GPRs R0..R63 (R47=SP, R62=sink, R63=zero), SR58=link.
(defabi-isa-numbered crusoe "R" 64)

;; Transmeta Crusoe VLIW was internal to Code Morphing Software with no published native C ABI;
;; assign automatically with SP in R47 and link in SR58.
(defabi-auto crusoe-auto :isa crusoe :word-bits 32 :align 8
  :sp "R47" :link :sr58
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :ref "[BF-INSIDE] automatic assignment (no published Crusoe VLIW C ABI)")
