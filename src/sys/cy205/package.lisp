;;;; package.lisp - CDC Cyber 200 Model 205 machine package (:sys.cy205).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.cy205
  (:use :cl :core :lib :isa.cy200)
  (:export
   ;; Machine hardware revisions
   #:cy205hw
   ;; Constants
   #:+ram-bytes+ #:+ram-words+ #:+page-size+ #:+io-vpage+ #:+io-byte-base+
   ;; Machine state
   #:*cpu* #:*insns* #:*slices* #:*insn-limit* #:*slice-limit*
   #:*cy205-stop* #:*slice-done* #:*loaded*
   ;; Station processor console/channel I/O & OpenSIMH CDC peripherals
   #:*con-out* #:*con-out-len* #:*con-host-echo*
   #:*con-in* #:*con-in-len* #:*con-in-pos*
   #:cy205-io-reset #:cy205-con-reset #:cy205-con-load-bytes
   #:cy205-io-read #:cy205-io-write #:cy205-handle-exchange
   #:*cy205-chan* #:*cy205-6681* #:*cy205-con* #:*cy205-tty*
   #:cy205-simh-reset #:cy205-simh-tick #:cy205-simh-read #:cy205-simh-write #:cy205-simh-irq-p
   ;; Page-table MMU & physical word helpers
   #:cy205-mmu-reset #:cy205-map-page #:cy205-unmap-page #:cy205-translate
   #:cy205-phys-word #:cy205-set-phys-word
   ;; Loader & run loop
   #:cy205-load-hex-bytes
   #:cy205-power-on #:cy205-step-sys #:cy205-run-sys))

(in-package :sys.cy205)

(define-model-family cy205hw :role :machine)
