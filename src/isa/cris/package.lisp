;;;; package.lisp - the Axis CRIS v10 / v32 ISA package (src/isa/cris/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cris
  (:use :cl :core)
  (:export #:cris #:make-cris
           #:cris-r #:cris-sr #:cris-supr #:cris-ccs #:cris-ksp
           #:cris-pc #:cris-npc #:cris-delay-active #:cris-delay-pc
           #:cris-prefix-active #:cris-prefix-ea
           #:cris-exc #:cris-break-vec #:cris-flush-count
           #:+exc-none+ #:+exc-illegal+ #:+exc-break+ #:+exc-halt+
           #:cris-preg-read #:cris-preg-write #:cris-cond-p
           #:cris-encodings #:cris-encoding #:cris-feature
           #:cris-execute #:cris-decode #:cris-fetch16 #:cris-step #:cris-run
           #:cris-emit16 #:cris-emit32 #:cris-assemble
           #:cris-insn-cost #:cris-insn-cost-units))
