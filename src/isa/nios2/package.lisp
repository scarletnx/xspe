;;;; package.lisp - Altera/Intel Nios II (R1 & R2/CDX) ISA package.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.nios2
  (:use :cl :core)
  (:export #:nios2 #:make-nios2
           #:nios2-r #:nios2-ctl #:nios2-pc #:nios2-npc
           #:nios2-exc #:nios2-imm #:nios2-stop #:nios2-refused
           #:nios2-ll-valid #:nios2-ll-addr
           #:r1 #:r2
           #:r1-decode32 #:r1-execute32 #:r1-step #:r1-run #:r1-start
           #:r2-decode16 #:r2-decode32 #:r2-execute16 #:r2-execute32
           #:r2-step #:r2-run #:r2-start
           #:nios2-encode #:nios2-assemble #:nios2-write-code
           #:nios2-encodings #:nios2-encoding))
