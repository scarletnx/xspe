;;;; params.lisp - PC (i440FX / ISA / XenFV) sizes, clocks, and shared state handles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pc)

(defconstant +cpu-hz+ 100000000)
(defconstant +ram-max-mib+ 129024)
(defconstant +ram-max-top+ #x2000000000)  ; 128 GiB ceiling in wide space
(defconstant +ver-base+ #x3000000000)     ; at 192 GiB: 4-byte code-page versions
(defconstant +wide-bits-min+ 39)          ; >= 512 GiB wide space (overlays above 256 GiB)
(defconstant +bios-max+ #x400000)         ; 4 MiB max BIOS / OVMF code image
(defconstant +ioapic-base+ #xFEC00000)
(defconstant +lapic-size+ #x1000)
(defconstant +slice+ 20000)

(declaim (type u64 *ticks* *insns*)
         (type u32 *opt-board* *opt-bios* *opt-ovmf-code* *opt-ovmf-vars* *opt-mem*)
         (type i440fx-pmc *pmc*)
         (type piix3-isa *piix3*))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *opt-board* 0)
(defparameter *opt-bios* #xFFFFFFFF)
(defparameter *opt-ovmf-code* #xFFFFFFFF)
(defparameter *opt-ovmf-vars* #xFFFFFFFF)
(defparameter *opt-mem* 0)                 ; MiB, 0: the row's default
(defparameter *pmc* (make-i440fx-pmc))
(defparameter *piix3* (make-piix3-isa))

(defun pit-now () (floor (* *ticks* +i8254-hz+) +cpu-hz+))
(defun rtc-now () (floor (* *ticks* +rtc-hz+) +cpu-hz+))
(defun pm-now () (floor (* *ticks* +acpipm-hz+) +cpu-hz+))
