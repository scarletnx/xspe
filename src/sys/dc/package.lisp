;;;; package.lisp - the SYS.DC package: SH-4, 16 MiB Main RAM, 8 MiB VRAM, Holly, PVR2, ELF/1ST_READ.BIN loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.dc
  (:use :cl :core :lib :isa.sh)
  (:export
    ;; CPU, clocks and run state (sched.lisp, loop.lisp)
    #:*cpu* #:*now* #:*insns* #:*frames* #:*dc-stop* #:*frame-limit* #:*insn-limit*
    #:*cpi* #:*unmapped* #:*scif-bytes* #:*ta-writes* #:*entry*
    #:dc-clock-usec #:dc-reset #:dc-boot #:dc-step #:dc-run
    ;; memory regions (sched.lisp)
    #:+bios+ #:+flash+ #:+aica-ram+ #:+vram+ #:+vram-size+ #:+ram+ #:+ram-size+ #:+screen+
    #:*bios-size* #:*flash-size*
    ;; Holly / PVR2 / Bus (holly.lisp, pvr.lisp, bus.lisp)
    #:dc-read8 #:dc-read16 #:dc-read32 #:dc-write8 #:dc-write16 #:dc-write32 #:dc-peek32
    #:*sb-istnrm* #:*sb-iml6nrm* #:*pvr-line* #:*pvr-renders*
    ;; loaders (loader.lisp)
    #:image-load #:image-parse-bytes #:bios-load #:flash-load
    ;; picture (present.lisp)
    #:dc-size #:screen-pixel #:dc-frame-hash #:dc-show #:*hash-every*))
