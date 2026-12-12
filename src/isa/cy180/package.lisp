;;;; package.lisp - CDC Cyber 180 64-bit Virtual State ISA package (:isa.cy180).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cy180
  (:use :cl :core)
  (:export
   ;; State struct and accessors
   #:cy180 #:make-cy180
   #:cy180-x #:cy180-a #:cy180-p #:cy180-np
   #:cy180-mon #:cy180-pm #:cy180-pmask #:cy180-tcond
   #:cy180-asid #:cy180-tpva #:cy180-exc #:cy180-exc-code #:cy180-state170
   ;; Exception constants
   #:+exc-none+ #:+exc-illegal+ #:+exc-halt+ #:+exc-trap+ #:+exc-exchange+
   #:+exc-prot-fault+ #:+exc-seg-fault+ #:+exc-div-zero+ #:+exc-overflow+
   ;; Condition flag bits (Processor Mode / Condition flags)
   #:+pm-z+ #:+pm-n+ #:+pm-c+ #:+pm-v+ #:+pm-fp+
   ;; PVA helpers
   #:cy180-pva-ring #:cy180-pva-seg #:cy180-pva-off
   #:cy180-make-pva #:cy180-pva-add
   ;; Memory & bus hooks
   #:cy180-load #:cy180-store
   #:cy180-vmem-read8 #:cy180-vmem-read16 #:cy180-vmem-read32 #:cy180-vmem-read64
   #:cy180-vmem-write8 #:cy180-vmem-write16 #:cy180-vmem-write32 #:cy180-vmem-write64
   ;; Instruction length, decode, execute, step and run loop
   #:cy180-insn-len #:cy180-fetch
   #:cy180-decode #:cy180-execute #:cy180-reset #:cy180-step #:cy180-run
   ;; Assembler and emitter
   #:cy180-assemble #:cy180-load-program #:cy180-emit16
   ;; Generic CPU cost helpers
   #:cy180-insn-cost #:cy180-insn-cost-units))
