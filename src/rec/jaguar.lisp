;;;; jaguar.lisp - Jaguar DRAM, Cartridge ROM and Boot ROM on the shared 68000 recompiler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(define-rec-m68k-machine
  :step sys.jaguar::jaguar-step
  :step-block sys.jaguar::jaguar-step-block
  :peek16 sys.jaguar:jag-peek16
  :now sys.jaguar:*now*
  :next-event sys.jaguar::*next-event*
  :insns sys.jaguar:*insns*
  :insn-limit sys.jaguar:*insn-limit*
  :machine :sys.jaguar
  :rom-size 0
  :extra-code-p (or (and (>= a sys.jaguar:+cart-base+)
                         (< (- a sys.jaguar:+cart-base+) (- sys.jaguar:+cart-size+ margin)))
                    (and (= sys.jaguar:*boot-loaded* 1)
                         (>= a sys.jaguar:+boot-base+)
                         (< (- a sys.jaguar:+boot-base+) (- sys.jaguar:+boot-size+ margin)))))
