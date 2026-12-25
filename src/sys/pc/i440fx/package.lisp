;;;; package.lisp - the SYS.PC package: i440FX, ISA PC/AT, and XenFV board family.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.pc
  (:use :cl :core :lib :isa.i386 :dev :dev.bus.pci :dev.bus.i440fx :dev.bus.isa
        :dev.irq.i8259 :dev.irq.ioapic :dev.irq.lapic
        :dev.timer.i8254 :dev.timer.rtc :dev.timer.acpipm
        :dev.io.uart :dev.misc.fwcfg)
  (:import-from #:isa.i386 #:*cpu*)
  (:export
    ;; models
    #:pc #:i440fx #:isapc #:xenfv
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

(in-package :sys.pc)

(define-model-family pc :role :machine)
