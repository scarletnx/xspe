;;;; package.lisp - the SYS.PC package: the PCs of models.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; the processor's state: long.lisp has it in a build with IA-32e mode
(in-package :isa.i386)
(build-case
  (:x86-sys nil)
  (t (declaim (type i386 *cpu*))
     (defparameter *cpu* (make-i386))))

(defpackage :sys.pc
  (:use :cl :core :lib :isa.i386 :dev :dev.bus.pci :dev.bus.i440fx :dev.bus.isa
        :dev.irq.i8259 :dev.irq.ioapic :dev.irq.lapic
        :dev.timer.i8254 :dev.timer.rtc :dev.timer.acpipm
        :dev.io.uart :dev.misc.fwcfg :dev.bus.chipset)
  (:import-from #:isa.i386 #:*cpu*)
  (:import-from #:dev.storage.blk #:blk #:make-blk #:blk-open #:blk-bytes)
  (:export
    ;; facts.lisp
    #:pc-has #:pc-value #:*pc* #:pc-find #:pc-list #:str-put
    ;; params.lisp
    #:+cpu-hz+ #:+ram-max-mib+ #:+bios-max+
    #:*cpu* #:*ticks* #:*insns* #:*opt-board*
    ;; mem.lisp
    #:*ram-size* #:*ram-top* #:*ram-high* #:*a20-mask* #:*bios-ea* #:*bios-size*
    #:ram-split #:ram-end #:pc-phys-read #:pc-phys-write
    ;; board.lisp & simhdev.lisp
    #:pc-reset #:pc-isa-irq
    #:*s100* #:*i8251* #:*simhdisk* #:*ttysimh*
    #:pc-simh-reset #:pc-simh-tick #:pc-simh-irq-p
    ;; cpu.lisp
    #:+cpu-go+ #:+cpu-stop+ #:+cpu-off+ #:cpu-run #:*cpu-stopped* #:*cpu-faulted* #:say-cpu
    ;; options
    #:*opt-bios* #:*opt-ovmf-code* #:*opt-ovmf-vars* #:*opt-mem*
    #:*opt-hd* #:*opt-hd-rw* #:*opt-cdrom* #:*opt-vgabios*))
