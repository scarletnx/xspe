;;;; package.lisp - the AMD Am29000/Am29050 family package.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.amd29k
  (:use :cl :core)
  (:export
   ;; models
   #:amd29k-models #:amd29k-model-isa #:amd29k-model-name
   #:am29000 #:am29050
   ;; state
   #:a29k-cpu #:make-a29k-cpu
   #:a29k-gr #:a29k-lr #:a29k-sr #:a29k-acc #:a29k-tlb #:a29k-mem
   #:a29k-pc #:a29k-npc #:a29k-stop #:a29k-trap
   #:a29k-reset #:a29k-read-reg #:a29k-write-reg
   #:a29k-read-sr #:a29k-write-sr
   #:a29k-r8 #:a29k-w8 #:a29k-r16 #:a29k-w16 #:a29k-r32 #:a29k-w32
   ;; SR indices
   #:+sr-vab+ #:+sr-ops+ #:+sr-cps+ #:+sr-cfg+ #:+sr-cha+ #:+sr-chd+ #:+sr-chc+
   #:+sr-rbp+ #:+sr-tmc+ #:+sr-tmr+ #:+sr-pc0+ #:+sr-pc1+ #:+sr-pc2+ #:+sr-mmu+ #:+sr-lru+
   #:+sr-ipc+ #:+sr-ipa+ #:+sr-ipb+ #:+sr-q+ #:+sr-alu+ #:+sr-bp+ #:+sr-fc+ #:+sr-cr+
   #:+sr-fpe+ #:+sr-int+ #:+sr-fps+ #:+sr-exop+
   ;; executors / decoders / step / run per model
   #:am29000-decode #:am29000-execute #:am29000-step #:am29000-run
   #:am29050-decode #:am29050-execute #:am29050-step #:am29050-run
   ;; encoder & assembler
   #:a29k-enc #:a29k-assemble #:a29k-load
   ;; cost model (cost.lisp)
   #:amd29k-29050-gcc #:amd29k-insn-cost #:amd29k-insn-cost-units))
