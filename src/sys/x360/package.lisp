;;;; package.lisp - the SYS.X360 package: Xenon CPU, 512 MiB unified memory, XEX2/ELF64 loader and kernel HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.x360
  (:use :cl :core :lib :isa.ppc)
  (:export
    ;; machine state, hardware threads and clock (sched.lisp, loop.lisp)
    #:*thr0* #:*thr1* #:*thr2* #:*thr3* #:*thr4* #:*thr5* #:*hw-thread* #:cur-cpu
    #:*now* #:*insns* #:*frames* #:*cpi* #:*frame-limit* #:*insn-limit*
    #:*x360-stop* #:*exit-code* #:*last-exc* #:*last-exc-pc*
    #:+cpu-hz+ #:+tb-hz+ #:+tb-ratio+ #:+frame-cycles+
    #:x360-select-thread #:x360-clock-usec #:x360-reset #:x360-run
    ;; 512 MiB unified memory map and allocators (mem.lisp)
    #:+phys-base+ #:+phys-size+ #:+virt-heap-base+ #:+virt-heap-end+
    #:+stack-top+ #:+stack-size+ #:+kpcr-base+ #:+hle-thunk-base+ #:+hle-thunk-size+
    #:+image-base+ #:+image-end+ #:+stage-base+ #:+inflate-scratch+ #:+kdata-base+
    #:x360-phys-translate #:x360-read8 #:x360-read16 #:x360-read32 #:x360-read64
    #:x360-write8 #:x360-write16 #:x360-write32 #:x360-write64 #:x360-peek32
    #:x360-virt-alloc #:x360-virt-free #:x360-phys-alloc #:x360-phys-free
    #:x360-alloc-size #:*phys-used* #:*virt-used*
    ;; framebuffer and picture (present.lisp)
    #:*fb-addr* #:*fb-w* #:*fb-h* #:*fb-stride* #:*fb-fmt* #:*fb-enabled*
    #:*vd-swap-count* #:*vbl-count* #:*pad-buttons* #:*hash-every*
    #:+fb-fmt-xrgb8888+ #:+fb-fmt-rgb565+
    #:x360-size #:x360-pixel #:x360-frame-hash #:x360-show #:x360-frame
    ;; xboxkrnl.exe and xam.xex ordinal HLE (krnl.lisp)
    #:+lib-xboxkrnl+ #:+lib-xam+
    #:krnl-reset #:krnl-thunk-addr #:krnl-export-data-addr #:krnl-dispatch
    #:*krnl-calls* #:*krnl-unknown-calls* #:*dbg-len* #:*dbg-buf*
    ;; loader (loader.lisp)
    #:*x360-entry* #:*x360-image-base* #:*x360-image-kind* #:*x360-imports-bound*
    #:*x360-stack-size* #:*x360-module-flags* #:*x360-last-error*
    #:x360-load-bytes #:x360-load-file #:x360-boot))
