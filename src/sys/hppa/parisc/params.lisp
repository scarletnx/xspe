;;;; params.lisp - HP PA-RISC clocks, memory constants, CPU state, and shared devices.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.parisc)

(defconstant +cpu-hz+ 250000000)          ; 250 MHz PA-RISC nominal (B160L 160 MHz / C3700 750 MHz)
(defconstant +ram-max-mib+ 3840)
(defconstant +fw-max+ #x01000000)         ; 16 MiB firmware ceiling
(defconstant +stage-max+ #x04000000)      ; 64 MiB max boot image
(defconstant +em-parisc+ 15)              ; ELF e_machine for HP PA-RISC
(defconstant +slice+ 20000)
(defconstant +no-arg+ #xFFFFFFFF)

(declaim (type hppa *cpu*)
         (type uart *uart*)
         (type dev.input.ps2:kbc *kbc*)
         (type dev.video.vga:vga *vga*)
         (type u64 *ticks* *insns* *ram-size* *entry-pc*)
         (type u32 *fw-base* *fw-ea* *fw-size* *opt-bios* *opt-mem* *opt-vgabios* *opt-board* *vga-ready*))
(defparameter *cpu* (make-hppa))
(defparameter *uart* (make-uart :console 1))
(defparameter *kbc* (dev.input.ps2:make-kbc))
(defparameter *vga* (dev.video.vga:make-vga))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *ram-size* #x10000000)      ; 256 MiB default
(defparameter *fw-base* #xF0000000)
(defparameter *fw-ea* 0)
(defparameter *fw-size* 0)
(defparameter *entry-pc* #xF0000000)
(defparameter *opt-bios* #xFFFFFFFF)
(defparameter *opt-mem* 256)
(defparameter *opt-vgabios* #xFFFFFFFF)
(defparameter *opt-board* 0)
(defparameter *vga-ready* 0)
