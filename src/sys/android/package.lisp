;;;; package.lisp - the SYS.ANDROID package: AArch64 EL0, bionic TLS, ELF64/ET_DYN loader and Linux/bionic HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.android
  (:use :cl :core :lib :isa.a64)
  (:export
    ;; machine state and clock (sched.lisp, loop.lisp)
    #:*cpu* #:cur-cpu #:*now* #:*insns* #:*frames* #:*cpi* #:*frame-limit* #:*insn-limit*
    #:*android-stop* #:*exit-code* #:*last-exc* #:*last-exc-pc*
    #:+cpu-hz+ #:+cntfrq+ #:+cnt-ratio+ #:+frame-cycles+
    #:android-clock-usec #:android-reset #:android-run
    ;; 64-bit guest memory, bionic TLS, brk/mmap/malloc (mem.lisp)
    #:+aspace-bits+ #:+image-base+ #:+hle-thunk-base+ #:+hle-thunk-size+
    #:+tls-base+ #:+stack-top+ #:+brk-base+ #:+brk-end+ #:+malloc-base+ #:+malloc-end+
    #:+mmap-base+ #:+mmap-end+ #:+stage-base+
    #:+tls-slot-self+ #:+tls-slot-thread-id+ #:+tls-slot-errno+ #:+tls-slot-bionic-tls+
    #:+tls-slot-dtv+ #:+tls-slot-stack-guard+ #:+tls-stack-canary+
    #:android-read8 #:android-read16 #:android-read32 #:android-read64
    #:android-write8 #:android-write16 #:android-write32 #:android-write64
    #:android-peek32 #:android-brk #:android-mmap #:android-munmap
    #:android-malloc #:android-free #:*brk-cur* #:*mmap-cursor* #:*malloc-used*
    ;; display surface and picture (present.lisp)
    #:*fb-addr* #:*fb-w* #:*fb-h* #:*fb-stride* #:*fb-fmt* #:*fb-enabled*
    #:*present-count* #:*vbl-count* #:*hash-every*
    #:+fb-fmt-rgba8888+ #:+fb-fmt-rgb565+
    #:android-size #:android-pixel #:android-frame-hash #:android-show #:android-frame
    ;; Linux AArch64 SVC and bionic HLE hooks (svc.lisp)
    #:+hook-log-print+ #:+hook-log-write+ #:+hook-malloc+ #:+hook-calloc+ #:+hook-free+
    #:+hook-memcpy+ #:+hook-memmove+ #:+hook-memset+ #:+hook-strlen+ #:+hook-puts+
    #:+hook-exit+ #:+hook-errno+ #:+hook-cxa-atexit+ #:+hook-present+ #:+hook-abort+
    #:svc-reset #:bionic-thunk-addr #:bionic-lookup-name #:svc-dispatch #:bionic-dispatch
    #:*svc-calls* #:*svc-unknown-calls* #:*bionic-calls* #:*stdout-len* #:*stdout-buf*
    #:*log-len* #:*log-buf* #:*log-count* #:*cur-pid* #:*cur-tid*
    ;; ELF64 / ET_DYN loader (loader.lisp)
    #:*android-entry* #:*android-load-bias* #:*android-image-kind*
    #:*android-relocs-applied* #:*android-imports-bound*
    #:android-load-bytes #:android-load-file #:android-boot))
