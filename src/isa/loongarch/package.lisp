;;;; package.lisp - LoongArch ISA package definition.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.loongarch
  (:use :cl :core)
  (:export #:loongarch #:make-loongarch
           #:loongarch-r #:loongarch-f #:loongarch-fcc #:loongarch-fcsr
           #:loongarch-ll-valid #:loongarch-ll-addr
           #:loongarch-csr #:loongarch-iocsr #:loongarch-timer
           #:loongarch-pc #:loongarch-npc #:loongarch-exc
           #:loongarch-vh #:loongarch-xh
           #:+exc-none+ #:+exc-illegal+ #:+exc-syscall+ #:+exc-break+
           #:+exc-bce+ #:+exc-dbcl+ #:+exc-idle+ #:+exc-fpe+
           #:la-load #:la-store #:la-step #:la-run
           #:la-decode #:la-exec #:la-exec-index
           #:la-emit32 #:la-disasm #:la-disasm-all #:la-asm #:la-asm-all
           #:la-encodings #:la-encoding #:la-features #:la-args #:la-imms
           #:la-model-encodings #:la-scalar-encodings #:la-vector-encodings
           #:la-csr-read #:la-csr-write #:la-fcsr-read #:la-fcsr-write
           #:la-crc32 #:la-crcc32
           #:loongarch-la464-gcc #:loongarch-la664-gcc
           #:loongarch-loongarch64-gcc #:loongarch-la64v1-0-gcc #:loongarch-la64v1-1-gcc
           #:loongarch-la32v1-0-gcc #:loongarch-la32rv1-0-gcc
           #:loongarch-la264-gcc #:loongarch-la364-gcc
           #:la-insn-cost #:la-insn-cost-units
           #:loongarch-insn-cost #:loongarch-insn-cost-units))
