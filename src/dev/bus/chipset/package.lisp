;;;; package.lisp - the DEV.BUS.CHIPSET package: PC chipsets and super I/Os as tables of registers and their effects.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.bus.chipset
  (:use :cl :core :lib)
  (:export
    #:defchip #:chip-names #:chip-index #:chip-known-p #:chip-parts #:chip-rules
    #:*chips-n* #:chips-clear #:chips-add #:chips-power-on #:chips-wire-rows #:chips-changed
    #:chips-ram-p #:chips-out #:chips-smram-at #:chips-smram-to
    #:chips-pci-present-p #:chips-pci-read #:chips-pci-write #:chips-card-kind #:chips-set-reg #:chips-pci-reg
    #:chips-port-p #:chips-port-read #:chips-port-write
    #:+out-ide0+ #:+out-ide1+ #:+out-bios-write+ #:+out-bios-timer+))
