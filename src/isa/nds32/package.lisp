;;;; package.lisp - Andes NDS32 (AndeStar V3) ISA package.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.nds32
  (:use :cl :core)
  (:export #:nds32 #:nds16 #:make-nds32
           #:nds32-r #:nds32-f #:nds32-fpcsr
           #:nds32-d0lo #:nds32-d0hi #:nds32-d1lo #:nds32-d1hi
           #:nds32-sr #:nds32-usr #:nds32-ll-valid #:nds32-ll-addr
           #:nds32-pc #:nds32-npc #:nds32-exc
           #:+exc-none+ #:+exc-illegal+ #:+exc-syscall+ #:+exc-break+
           #:+exc-trap+ #:+exc-standby+ #:+exc-refused+ #:+exc-arith+
           #:+exc-align+ #:+exc-float+ #:nds32-swid #:nds32-fault
           #:nds-deliver #:nds-interrupt
           #:nds-load-be16 #:nds-load-be32 #:nds-emit16 #:nds-emit32
           #:nds-r8 #:nds-r16 #:nds-r32 #:nds-r64
           #:nds-w8 #:nds-w16 #:nds-w32 #:nds-w64
           #:nds-fs-read #:nds-fs-write #:nds-fd-read #:nds-fd-write
           #:nds-sr-read #:nds-sr-write #:nds-usr-read #:nds-usr-write
           #:nds32-decode #:nds16-decode #:nds32-exec #:nds16-exec
           #:nds-step #:nds-run #:nds-asm #:nds-load-program
           #:nds-encodings #:nds-model-encodings #:nds-extension-encodings #:nds-scalar-encodings
           #:nds32-n13-gcc #:nds32-n6-gcc #:nds32-n7-gcc #:nds32-n8-gcc #:nds32-n9-gcc
           #:nds32-n10-gcc #:nds32-n12-gcc #:nds32-e8-gcc #:nds32-d10-gcc #:nds32-d15-gcc
           #:nds-insn-cost #:nds-insn-cost-units))
