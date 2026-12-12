;;;; arc700.lisp - ARC 700 model (src/isa/arc/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.arc)

;; No :arcv2 feature: a 16-bit instruction is a major opcode above 0xB
;; (opcodes/arc-dis.c arc_insn_length), and sexw/extw/normw keep their ARC 700 names.
(defmodel arc700 :family arc :isa (arc32 arc16) :role :cpu
  :cpu 2 :identity #x34
  :doc "ARC 700 scalar integer set. Instruction length follows the ARC 700 major-opcode rule")
