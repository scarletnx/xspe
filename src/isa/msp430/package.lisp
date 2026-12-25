;;;; package.lisp - the TI MSP430 / MSP430X ISA package (src/isa/msp430/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.msp430
  (:use :cl :core)
  (:export #:msp430 #:make-msp430 #:msp430-r
           #:msp430-pc #:msp430-npc #:msp430-exc
           #:msp430-ext-active #:msp430-ext-al #:msp430-ext-srxt #:msp430-ext-dsxt
           #:+sr-c+ #:+sr-z+ #:+sr-n+ #:+sr-gie+ #:+sr-cpuoff+ #:+sr-v+
           #:+exc-none+ #:+exc-illegal+ #:+exc-halted+
           #:msp430-rget #:msp430-rset #:msp430-sr #:msp430-load #:msp430-store
           #:msp430-encodings #:msp430-encoding #:msp430-feature
           #:msp430-execute #:msp430-decode #:msp430-fetch16 #:msp430-reset-pc #:msp430-step #:msp430-run
           #:msp430-emit16 #:msp430-assemble #:msp430-load-program
           #:msp430-gcc #:msp430x-gcc #:msp430-430xv2-gcc
           #:msp430-mpy16-gcc #:msp430-mpy32-gcc #:msp430-f5series-gcc
           #:msp430-insn-cost #:msp430-insn-cost-units))
