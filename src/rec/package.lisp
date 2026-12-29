;;;; package.lisp - the REC package: the recompiler (guest code -> x86-64 machine code).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :rec
  (:use :cl :core :isel)
  (:export
    ;; the host register map (regmap.lisp)
    #:*rec-regmap* #:rec-reg
    ;; the run loop (run.lisp): a drop-in for the guest's run loop
    #:rec-run #:rec-run-one #:rec-run-until-hook #:rec-reset #:rec-step #:rec-translate
    #:*rec-blocks* #:*rec-native* #:*rec-fallback* #:rec-entered #:rec-linked #:*rec-enabled*
    #:rec-ran #:rec-ran-native #:*rec-resets* #:*rec-lock-waits*
    ;; the emitters made from the isel plans (gen.lisp)
    #:rec-native #:rec-ends-block-p #:rec-hook-p #:rec-covered-names
    ;; host-calibrated CPU vs GPU placement (place.lisp)
    #:place-cpu-mhz #:place-derive-params
    ;; declarative CFG, DEFABI prologue, and RTTI function discovery (discover.lisp)
    #:define-rec-discover
    #:+disc-kind-other+ #:+disc-kind-call+ #:+disc-kind-branch+ #:+disc-kind-cond-br+
    #:+disc-kind-ret+ #:+disc-kind-icall+ #:+disc-kind-prologue+ #:+disc-kind-sp-sub+
    #:+disc-kind-invalid+ #:+disc-kind-cond-call+
    #:+disc-src-seed+ #:+disc-src-call+ #:+disc-src-rtti+ #:+disc-src-prologue+))

;; the x86 family's forms by their names (emitx86.lisp, genx86.lisp), in a build whose CPU host is x86-64 or IA-32:
;; an A64 build loads no isa/x86
(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (find-package :isa.x86) (use-package :isa.x86 :rec)))

;; Shared by standalone branch folds and complete guest translators.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec::rec-word-type (guest ib)
    "the type of GUEST's instruction word, from DEFCONTROL's :insn-bytes IB: u32 for 2 or 4 bytes (every
     guest with words, including 16-bit sub-ISAs, and for instructions of varying size such as the 68000's,
     whose decoder takes their first two 16-bit words), u64 for 8 (the C bitcode's)"
    (case ib
      ((1 2 4 :variable) 'core:u32)
      (8 'core:u64)
      (t (error "the recompiler takes instruction words of 1, 2, 4 or 8 bytes; ~S's DEFCONTROL :insn-bytes is ~S"
                guest ib)))))
