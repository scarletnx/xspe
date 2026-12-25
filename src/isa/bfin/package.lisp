;;;; package.lisp - Analog Devices Blackfin ISA package (src/isa/bfin/README.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.bfin
  (:use :cl :core)
  (:export #:bfin #:make-bfin
           #:bfin-d #:bfin-preg #:bfin-i #:bfin-m #:bfin-b #:bfin-l
           #:bfin-a0 #:bfin-a1 #:bfin-astat
           #:bfin-rets #:bfin-reti #:bfin-retx #:bfin-retn #:bfin-rete
           #:bfin-lc0 #:bfin-lt0 #:bfin-lb0 #:bfin-lc1 #:bfin-lt1 #:bfin-lb1
           #:bfin-cycles #:bfin-cycles2
           #:bfin-usp #:bfin-seqstat #:bfin-syscfg #:bfin-emudat #:bfin-imask
           #:bfin-pc #:bfin-npc #:bfin-exc #:bfin-exc-arg #:bfin-outc-last #:bfin-halted
           #:+exc-none+ #:+exc-illegal+ #:+exc-excpt+ #:+exc-raise+
           #:+exc-emu+ #:+exc-idle+ #:+exc-halt+ #:+exc-abort+ #:+exc-assert+
           #:+astat-az+ #:+astat-an+ #:+astat-ac0-copy+ #:+astat-v-copy+
           #:+astat-cc+ #:+astat-aq+ #:+astat-rnd-mod+ #:+astat-ac0+ #:+astat-ac1+
           #:+astat-av0+ #:+astat-av0s+ #:+astat-av1+ #:+astat-av1s+ #:+astat-v+ #:+astat-vs+
           #:bfin-encodings #:bfin-encoding #:bfin-encoding-width
           #:bfin-allreg-read #:bfin-allreg-write
           #:bfin-astat-bit #:bfin-set-astat-bit
           #:bfin-acc-sext40 #:bfin-acc-pack40
           #:bfin16-execute #:bfin32-execute #:bfin16-decode #:bfin32-decode
           #:bfin-fetch16 #:bfin-step #:bfin-run
           #:bfin-emit16 #:bfin-emit32 #:bfin-assemble #:bfin-load-program
           #:bfin-gcc
           #:bf512-gcc #:bf514-gcc #:bf516-gcc #:bf518-gcc
           #:bf522-gcc #:bf523-gcc #:bf524-gcc #:bf525-gcc #:bf526-gcc #:bf527-gcc
           #:bf531-gcc #:bf532-gcc #:bf533-gcc #:bf534-gcc #:bf536-gcc #:bf537-gcc #:bf538-gcc #:bf539-gcc
           #:bf542-gcc #:bf544-gcc #:bf547-gcc #:bf548-gcc #:bf549-gcc
           #:bf561-gcc #:bf592-gcc
           #:bfin-insn-cost #:bfin-insn-cost-units))
