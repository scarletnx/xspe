;;;; package.lisp - Fujitsu FR-V VLIW ISA package (src/isa/frv/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.frv
  (:use :cl :core)
  (:export #:frv #:make-frv
           #:frv-gr #:frv-fr #:frv-cpr #:frv-acc
           #:frv-ccr #:frv-cccr #:frv-lr #:frv-lcr #:frv-psr #:frv-tbr
           #:frv-iacc0h #:frv-iacc0l #:frv-fsr0 #:frv-msr0 #:frv-msr1
           #:frv-pcsr #:frv-bpsr #:frv-hsr0 #:frv-gner0 #:frv-gner1 #:frv-fner0 #:frv-fner1
           #:frv-pc #:frv-npc #:frv-exc #:frv-exc-arg
           #:+exc-none+ #:+exc-illegal+ #:+exc-trap+ #:+exc-div0+ #:+exc-break+ #:+exc-mtrap+
           #:frv-encodings #:frv-encoding #:frv-feature
           #:frv-gr-read #:frv-gr-write
           #:frv-icc-read #:frv-icc-write #:frv-fcc-read #:frv-fcc-write
           #:frv-cr-read #:frv-cr-write #:frv-spr-read #:frv-spr-write
           #:frv-execute #:frv-decode #:frv-fetch #:frv-step #:frv-run
           #:frv-emit32 #:frv-assemble #:frv-load-program
           #:frv-gcc #:fr300-gcc #:fr400-gcc #:fr405-gcc #:fr450-gcc
           #:fr500-gcc #:fr550-gcc #:tomcat-gcc
           #:frv-insn-cost #:frv-insn-cost-units))
