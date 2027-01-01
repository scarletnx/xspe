;;;; package.lisp - the ISA.A32 package: AArch32's A32, T32 and T16 instructions at EL0 (docs/a32-from-sail.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.a32
  (:use :cl :core)
  (:export
    ;; the state (state.lisp)
    #:arm #:make-arm #:arm-p #:copy-arm #:arm-r #:arm-cpsr #:arm-pc #:arm-npc #:arm-exc
    #:arm-d #:arm-fpscr #:arm-tpidrurw #:arm-tpidruro #:arm-excl-on #:arm-clear-exclusive
    #:a32-counter #:host-a32-counter
    #:+exc-none+ #:+exc-illegal+ #:+exc-unpredictable+ #:+exc-syscall+ #:+exc-breakpoint+ #:+exc-alignment+
    ;; the encodings (defa.lisp, gen/enc.lisp)
    #:defa32enc #:defa32 #:deft32 #:deft16 #:a32-encoding #:a32-encodings
    ;; the guest role (exec.lisp)
    #:a32-execute #:t32-execute #:t16-execute #:a32-decode #:t32-decode #:t16-decode
    #:a32-uncond-execute #:a32-uncond-decode
    #:arm-step #:arm-run #:it-advance #:arm-cpsr-advance-it #:arm-step-of #:arm-take-exception-of #:arm-reset-of #:arm-handle-exception #:define-arm-swi-hooks
    ;; the privileged state of a model with :privileged (mode.lisp)
    #:arm-bank #:arm-spsr #:arm-irq-line #:arm-fiq-line #:arm-vbase #:arm-halted
    ;; CP15 of a model with :cp15 (cp15.lisp)
    #:arm-cp15 #:arm-cp15-written #:arm-cp15-read #:arm-cp15-write #:arm-tcm-base #:arm-tcm-size
    #:+cp15-control+ #:+cp15-dcacheable+ #:+cp15-icacheable+ #:+cp15-bufferable+ #:+cp15-dap+
    #:+cp15-region+ #:+cp15-dlock+ #:+cp15-ilock+ #:+cp15-dtcm+ #:+cp15-itcm+ #:+cp15-trace+
    #:+cp15-auxctrl+ #:+cp15-cpacr+ #:+cp15-ttbr0+ #:+cp15-ttbr1+ #:+cp15-ttbcr+ #:+cp15-dacr+
    #:+cp15-dfsr+ #:+cp15-ifsr+ #:+cp15-far+ #:+cp15-wfar+ #:+cp15-prrr+ #:+cp15-nmrr+ #:+cp15-fcse+
    #:+cp15-contextid+ #:+cp15-tpidrprw+ #:+cp15-mpidr+ #:+cp15-tlblock+
    #:+mode-usr+ #:+mode-fiq+ #:+mode-irq+ #:+mode-svc+ #:+mode-abt+ #:+mode-und+ #:+mode-sys+
    #:+vec-reset+ #:+vec-undef+ #:+vec-svc+ #:+vec-pabt+ #:+vec-dabt+ #:+vec-irq+ #:+vec-fiq+
    #:arm-mode #:arm-bank-of #:arm-switch-mode #:arm-write-cpsr #:arm-spsr-of #:arm-set-spsr-of
    #:arm-user-r #:arm-set-user-r #:arm-mode-r13 #:arm-set-mode-r13
    #:arm-enter-exception #:arm-take-exception #:arm-take-interrupt #:arm-exception-return #:arm-reset
    #:a32-has #:a32-models
    ;; the short-descriptor page tables (short.lisp)
    #:arm-short #:arm-short-v5 #:arm-short-status #:arm-short-root
    ;; a machine's bus (bus.lisp, XSPE_A32_BUS): defined again by the machine
    #:arm-bus-read8 #:arm-bus-read16 #:arm-bus-read32 #:arm-bus-read64
    #:arm-bus-write8 #:arm-bus-write16 #:arm-bus-write32 #:arm-bus-write64
    ;; the pages its MMU found (pages.lisp, XSPE_A32_PAGES)
    #:arm-pages-clear #:arm-pages-forget #:arm-store-page-forget #:arm-page-keep #:arm-page-place #:a32-pages-p
    ;; cost model + GCC ARM AArch32 -mcpu= fallback models (cost.lisp)
    #:a32-gcc #:a32-insn-cost #:a32-insn-cost-units
    #:a32-fetch-units #:a32-form-units #:a32-const-units
    #:a32-arm7tdmi-gcc #:a32-arm9tdmi-gcc #:a32-arm926ej-s-gcc #:a32-arm946e-s-gcc
    #:a32-arm1020e-gcc #:a32-arm1136jf-s-gcc #:a32-arm1176jzf-s-gcc #:a32-mpcore-gcc
    #:a32-xscale-gcc #:a32-fa526-gcc #:a32-fa626-gcc #:a32-marvell-pj4-gcc
    #:a32-cortex-m0-gcc #:a32-cortex-m0plus-gcc #:a32-cortex-m1-gcc #:a32-cortex-m3-gcc
    #:a32-cortex-m4-gcc #:a32-cortex-m7-gcc #:a32-cortex-m23-gcc #:a32-cortex-m33-gcc
    #:a32-cortex-m55-gcc #:a32-cortex-m85-gcc
    #:a32-cortex-r4-gcc #:a32-cortex-r5-gcc #:a32-cortex-r7-gcc #:a32-cortex-r8-gcc
    #:a32-cortex-r52-gcc #:a32-cortex-r52plus-gcc
    #:a32-cortex-a5-gcc #:a32-cortex-a7-gcc #:a32-cortex-a8-gcc #:a32-cortex-a9-gcc
    #:a32-cortex-a12-gcc #:a32-cortex-a15-gcc #:a32-cortex-a17-gcc #:a32-cortex-a32-gcc
    #:a32-cortex-a35-gcc #:a32-cortex-a53-gcc #:a32-cortex-a55-gcc #:a32-cortex-a57-gcc
    #:a32-cortex-a72-gcc #:a32-cortex-a73-gcc #:a32-cortex-a75-gcc #:a32-cortex-a76-gcc
    #:a32-krait-gcc))

(in-package :isa.a32)

;;; The build's AArch32 models (cmake/models.cmake: XSPE_A32_MODELS; src/core/model.lisp): each model's file names
;;; the ISAs A32, T32 and T16; the first model listed keeps those names, a later one (a machine's second CPU: the
;;; DS's ARM7 after its ARM9) gets A32-<NAME>, T32-<NAME> and T16-<NAME>, so the list's order decides the names
;;; (the recompiler's and every single-model build's are the first's). DEFA32, DEFT32 and DEFT16 (defa.lisp)
;;; define each instruction once a model, its body resolved for that model's features; each model has its
;;; executors and its step (exec.lisp: ARM-STEP-OF). They share one state, ARM.
(define-model-family a32)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun a32-models () (family-models 'a32 :cpu))

  (defun a32-isa (set model)
    "the ISA of instruction set SET (A32, T32 or T16) in MODEL (nil: the build's first model)"
    (if model (model-isa-of model set) set))

  (defun a32-set-of (isa)
    "the instruction set (A32, T32 or T16) of an AArch32 ISA"
    (or (find isa '(a32 t32 t16))
        (loop for m in (a32-models)
              thereis (find-if (lambda (set) (eq (model-isa-of m set) isa)) '(a32 t32 t16)))
        (error "~S is no AArch32 ISA" isa))))
