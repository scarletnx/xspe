;;;; package.lisp - LoongArch ISA package definition.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.loongarch
  (:use :cl :core)
  (:export #:loongarch #:make-loongarch
           #:loongarch-r #:loongarch-f #:loongarch-fcc #:loongarch-fcsr
           #:loongarch-ll-valid #:loongarch-ll-addr
           #:loongarch-csr #:loongarch-iocsr #:loongarch-timer
           #:loongarch-pc #:loongarch-npc #:loongarch-exc
           #:+exc-none+ #:+exc-illegal+ #:+exc-syscall+ #:+exc-break+
           #:+exc-bce+ #:+exc-dbcl+ #:+exc-idle+
           #:la-load #:la-store #:la-step #:la-run
           #:la-decode #:la-exec #:la-exec-index
           #:la-emit32 #:la-disasm #:la-disasm-all #:la-asm #:la-asm-all
           #:la-encodings #:la-encoding #:la-features #:la-args #:la-imms
           #:la-model-encodings #:la-scalar-encodings
           #:la-csr-read #:la-csr-write #:la-fcsr-read #:la-fcsr-write
           #:la-crc32 #:la-crcc32
           #:loongarch-la464-gcc #:loongarch-la664-gcc
           #:la-insn-cost #:la-insn-cost-units
           #:loongarch-insn-cost #:loongarch-insn-cost-units))
