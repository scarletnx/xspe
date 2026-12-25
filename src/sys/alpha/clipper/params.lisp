;;;; params.lisp - Alpha Clipper clocks, memory bounds, CPU state, and CLI option variables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.clipper)

(defconstant +cpu-hz+ 500000000)          ; 500 MHz EV67 nominal
(defconstant +ram-max-mib+ 2048)
(defconstant +hwrpb-addr+ #x10000)        ; SRM HWRPB base ([QEMU] dp264.c *(unverified)*)
(defconstant +pal-load-addr+ #x00004000)  ; Default PALcode physical load base *(unverified)*
(defconstant +kern-load-addr+ #x00310000) ; Default Linux/Alpha kernel load base *(unverified)*
(defconstant +stage-max+ #x04000000)      ; 64 MiB max boot image
(defconstant +slice+ 20000)
(defconstant +em-alpha+ #x9026)           ; ELF e_machine for DEC Alpha
(defconstant +no-arg+ #xFFFFFFFF)
(defconstant +overlay-span-bits+ 38)

(declaim (type alpha *cpu*)
         (type u64 *ticks* *insns* *ram-size* *entry-pc* *palbr*)
         (type u32 *opt-bios* *opt-mem* *opt-cdrom* *opt-vgabios* *opt-board* *pal-loaded*)
         (type (simple-array u32 (4)) *opt-hd* *opt-hd-rw*))
(defparameter *cpu* (make-alpha))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *ram-size* #x8000000)       ; 128 MiB default
(defparameter *entry-pc* #x00310000)
(defparameter *palbr* #x00004000)
(defparameter *pal-loaded* 0)
(defparameter *opt-bios* #xFFFFFFFF)
(defparameter *opt-mem* 128)
(defparameter *opt-hd* (make-array 4 :element-type 'u32 :initial-element #xFFFFFFFF))
(defparameter *opt-hd-rw* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *opt-cdrom* #xFFFFFFFF)
(defparameter *opt-vgabios* #xFFFFFFFF)
(defparameter *opt-board* 0)

(defun pit-now () (floor (* *ticks* +i8254-hz+) +cpu-hz+))
(defun rtc-now () (floor (* *ticks* +rtc-hz+) +cpu-hz+))
