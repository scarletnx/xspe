;;;; devices.lisp - the devices a row of models.lisp can name and what the board gets from each.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Chipsets and super I/Os are known by their descriptions (src/dev/bus/chipset, src/dev/io/superio) and need no
;;;; form here. A name with neither is missing: its PCs do not start and say so.

(in-package :sys.pc)

;;; ---- the PC/XT's keyboard port and 8255 ----
(define-pc-device (:kbc-pc :kbc-pc82) :features (:kbc :pc-switches))
(define-pc-device (:kbc-xt :kbc-xt86 :kbc-xtclone :kbc-pravetz) :features (:kbc :xt-switches))

;;; ---- the PC/AT's keyboard controller, clock, control port ----
(define-pc-device (:kbc-at :kbc-at-upi42) :features (:kbc))
(define-pc-device (:nvr-at :nvr-at-sec) :features (:rtc))
(define-pc-device (:port-92 :port-92-pci :port-92-key) :features (:port-92))

;;; ---- the peripherals of ISA cards, at their usual addresses on every board ----
(define-pc-device (:fdc-xt :fdc-at :fdc-at-nsc :fdc-at-nsc-dp8473 :fdc-at-compaq) :features (:fdc))
(define-pc-device (:ns8250 :ns16450 :ns16550) :features (:uart))
(define-pc-device :lpt-port :features (:lpt))
(define-pc-device (:ide-isa :ide-vlb :ide-pci) :features (:ide-pri))
(define-pc-device (:ide-isa-2ch :ide-vlb-2ch :ide-pci-2ch) :features (:ide-pri :ide-sec))
(define-pc-device :ide-isa-sec :features (:ide-sec))
(define-pc-device :cga :features (:cga))
