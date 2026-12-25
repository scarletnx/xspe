;;;; package.lisp - CDC Cyber 180 Virtual State machine package (:sys.cy180).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.cy180
  (:use :cl :core :lib :isa.cy180)
  (:shadow #:cy180-step-sys #:cy180-run-sys)
  (:export
   ;; Machine hardware revisions
   #:cy180hw
   ;; Constants
   #:+ram-bytes+ #:+page-size+ #:+max-segs+ #:+io-seg+
   ;; Machine state
   #:*cpu* #:*insns* #:*slices* #:*insn-limit* #:*slice-limit*
   #:*cy180-stop* #:*slice-done* #:*loaded*
   ;; Console / channel I/O & OpenSIMH CDC peripherals
   #:*con-out* #:*con-out-len* #:*con-host-echo*
   #:*con-in* #:*con-in-len* #:*con-in-pos*
   #:cy180-io-reset #:cy180-con-reset #:cy180-con-load-bytes
   #:cy180-io-read #:cy180-io-write #:cy180-handle-trap
   #:*cy180-chan* #:*cy180-6681* #:*cy180-con* #:*cy180-tty*
   #:cy180-simh-reset #:cy180-simh-tick #:cy180-simh-read #:cy180-simh-write #:cy180-simh-irq-p
   ;; Segmented PVA MMU & physical memory helpers
   #:cy180-mmu-reset #:cy180-map-seg #:cy180-map-page
   #:cy180-translate #:cy180-phys-read8 #:cy180-phys-write8
   #:cy180-phys-read64 #:cy180-phys-write64
   ;; Loader & run loop
   #:cy180-load-hex-bytes
   #:cy180-power-on #:cy180-step-sys #:cy180-run-sys))

(in-package :sys.cy180)

(define-model-family cy180hw :role :machine)
