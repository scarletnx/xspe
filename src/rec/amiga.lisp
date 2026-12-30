;;;; amiga.lisp - Amiga 500 Chip RAM and Kickstart ROM on the shared 68000 recompiler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(define-rec-m68k-machine
  :step sys.amiga::amiga-step
  :step-block sys.amiga::amiga-step-block
  :peek16 sys.amiga:ami-peek16
  :now sys.amiga:*now*
  :next-event sys.amiga::*next-event*
  :insns sys.amiga:*insns*
  :insn-limit sys.amiga:*insn-limit*
  :machine :sys.amiga
  :rom-size 0
  :extra-code-p (and (= sys.amiga:*kick-loaded* 1)
                     (>= a sys.amiga:+kick-rom+)
                     (< (- a sys.amiga:+kick-rom+) (- sys.amiga:+kick-size+ margin))))
