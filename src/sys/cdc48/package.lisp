;;;; package.lisp - the SYS.CDC48 package: the CDC 1604 and the 3000 series after it, a row a machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What a machine of the line is, its processor's model says already (src/isa/cdc48/model/): the words of core and
;;;; their width, the bank registers, the pages. The width gives the characters of a word, its octal digits, and whether
;;;; two core addresses fit in one word or take two. The row has only the rest.

(defpackage :sys.cdc48
  (:use :cl :core :lib :isa.cdc48)
  (:export
    #:cdc48hw
    #:define-cdc48-machine #:machine-fact #:isa-fact #:feature-p #:machine-name #:model-name
    ;; the processor, core and the run (io.lisp, loop.lisp)
    #:*cpu* #:*insns* #:*slices* #:*loaded* #:*insn-limit* #:*slice-limit* #:*stop* #:*slice-done*
    #:+mwords+ #:+word-bits+ #:+octal-digits+ #:+origins+ #:+buffer+ #:core-word #:core-set-word #:clear-core #:power-on #:cpu-step #:cpu-run
    ;; the console, the paper tape, the cards and the channels (io.lisp, simhdev.lisp)
    #:*selected-equip* #:*tty-host-echo* #:*tty-out* #:*tty-out-len* #:tty-reset #:bcd-to-ascii
    #:*pt-in-buf* #:*pt-in-pos* #:*pt-in-len* #:*pt-out-buf* #:*pt-out-len* #:pt-load-bytes #:card-load-bytes
    #:*chan-active* #:*chan-done* #:*chan-int-mask* #:io-reset #:tick-channels
    #:*cdc48-chan* #:*cdc48-6681* #:*cdc48-con* #:*cdc48-tty*
    #:cdc48-simh-reset #:cdc48-simh-tick #:cdc48-simh-read #:cdc48-simh-write #:cdc48-simh-irq-p
    ;; the core image (loader.lisp)
    #:load-octal-bytes))

(in-package :sys.cdc48)

(define-model-family cdc48hw :role :machine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *machine-row* nil "the build's machine: (MODEL :usec N :cards T-OR-NIL :shown-b N)")
  (defun model-name () (first *machine-row*))
  (defun machine-name () (string-downcase (symbol-name (model-name))))
  (defun machine-fact (key) (getf (rest *machine-row*) key))
  (defun isa-fact (key default) (cdc48-model-prop (model-name) key default))
  (defun feature-p (&rest any) "one of the features ANY of the processor's model"
    (some (lambda (f) (member f (isa-fact :features nil))) any)))

;; (define-cdc48-machine MODEL :usec N :cards T :shown-b N): the machine with the processor MODEL. USEC: the microseconds
;; of the nominal instruction, the virtual clock's; CARDS: a card reader is attached; SHOWN-B: the registers' line shows
;; B1 to BN.
(defmacro define-cdc48-machine (model &key usec cards shown-b)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *machine-row* '(,(intern (symbol-name model) :keyword) :usec ,usec :cards ,cards :shown-b ,shown-b))))
