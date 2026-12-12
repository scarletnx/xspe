;;;; package.lisp - the National Semiconductor NS32000 family package.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ns32k
  (:use :cl :core)
  (:export
   ;; models
   #:ns32k-models #:ns32k-model-isa #:ns32k-model-name
   #:ns32032 #:ns32532
   ;; state
   #:ns32k-cpu #:make-ns32k-cpu
   #:ns32k-r #:ns32k-f #:ns32k-pc #:ns32k-npc #:ns32k-fp #:ns32k-sp0 #:ns32k-sp1
   #:ns32k-sb #:ns32k-intbase #:ns32k-mod #:ns32k-psr #:ns32k-cfg #:ns32k-fsr
   #:ns32k-dbg #:ns32k-mmu #:ns32k-mem #:ns32k-stop #:ns32k-exc #:ns32k-refused
   #:ns32k-sp #:ns32k-reset #:ns32k-start
   #:ns32k-r8 #:ns32k-w8 #:ns32k-r16 #:ns32k-w16 #:ns32k-r32 #:ns32k-w32 #:ns32k-r64 #:ns32k-w64
   ;; flags & exception codes
   #:+psr-c+ #:+psr-t+ #:+psr-l+ #:+psr-f+ #:+psr-z+ #:+psr-n+
   #:+psr-u+ #:+psr-s+ #:+psr-p+ #:+psr-i+
   #:+exc-none+ #:+exc-illegal+ #:+exc-dvz+ #:+exc-flg+ #:+exc-svc+
   #:+exc-bpt+ #:+exc-priv+ #:+exc-fpu+ #:+exc-refused+
   ;; executors / decoders / step / run per model
   #:ns32032-decode #:ns32032-execute #:ns32032-step #:ns32032-run
   #:ns32532-decode #:ns32532-execute #:ns32532-step #:ns32532-run
   ;; assembler & encoder
   #:ns32k-enc-header #:ns32k-enc-disp #:ns32k-assemble #:ns32k-load))
