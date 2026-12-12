;;;; package.lisp - CDC Cyber 200 / Model 205 ISA package (:isa.cy200).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cy200
  (:use :cl :core)
  (:export
   ;; State struct and accessors
   #:cy200 #:make-cy200
   #:cy200-r #:cy200-p #:cy200-np #:cy200-mon
   #:cy200-df #:cy200-ptb #:cy200-faddr #:cy200-exc #:cy200-exc-code
   ;; Exception constants
   #:+exc-none+ #:+exc-illegal+ #:+exc-halt+ #:+exc-exchange+
   #:+exc-page-fault+ #:+exc-prot-fault+ #:+exc-div-zero+ #:+exc-vec-bound+
   ;; Vector modifier flags (g byte)
   #:+vg-half+ #:+vg-mask+ #:+vg-mask-zero+ #:+vg-bcast-a+ #:+vg-bcast-b+
   ;; Descriptor & bit-address helpers
   #:cy200-desc-len #:cy200-desc-base #:cy200-make-desc
   ;; Bit-addressed memory & bus hooks
   #:cy200-read-bit #:cy200-write-bit
   #:cy200-read-byte #:cy200-write-byte
   #:cy200-read-32 #:cy200-write-32
   #:cy200-read-64 #:cy200-write-64
   #:cy200-vmem-read8 #:cy200-vmem-read32 #:cy200-vmem-read64
   #:cy200-vmem-write8 #:cy200-vmem-write32 #:cy200-vmem-write64
   ;; Decode, execute, step and run loop
   #:cy200-insn-bits #:cy200-fetch
   #:cy200-decode #:cy200-execute #:cy200-reset #:cy200-step #:cy200-run
   ;; Assembler and emitter
   #:cy200-assemble #:cy200-load-program #:cy200-emit32
   ;; Generic CPU cost helpers
   #:cy200-insn-cost #:cy200-insn-cost-units))
