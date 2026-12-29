;;;; st.lisp - ST RAM programs and the high TOS ROM on the shared 68000 recompiler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(define-rec-m68k-machine
  :step sys.st:st-step
  :step-block sys.st::st-step-block
  :peek16 sys.st:st-peek16
  :now sys.st::*line-cycle*
  :next-event (sys.st::st-next-event)
  :insns sys.st:*insns*
  :insn-limit sys.st:*insn-limit*
  :machine :sys.st
  :ram-size sys.st:*ram-size*
  :rom-size 0
  :extra-code-p (and (>= a sys.st:*rom-base*) (> sys.st:*rom-size* margin)
                     (< (- a sys.st:*rom-base*) (- sys.st:*rom-size* margin))))
