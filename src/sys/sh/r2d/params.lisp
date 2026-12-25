;;;; params.lisp - SuperH R2D-PLUS / SHIX clocks, guest flat-memory layout, and options.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.r2d)

(defconstant +cpu-hz+ 240000000)          ; 240 MHz SH7751R nominal
(defconstant +pclk-hz+ 60000000)          ; 60 MHz peripheral clock (Pphi)
(defconstant +rom+  #x00000000)           ; Area 0: 16 MiB flash (r2d) / 64 KiB ROM (shix)
(defconstant +ram2+ #x08000000)           ; Area 2: 16 MiB SDRAM bank 0 (shix only)
(defconstant +ram+  #x0C000000)           ; Area 3: 64 MiB SDRAM (r2d) / 16 MiB (shix)
(defconstant +vram+ #x10000000)           ; Area 4: 8 MiB SM501 VRAM (r2d only)
(defconstant +vram-size+ #x00800000)
(defconstant +flash-size+ #x01000000)
(defconstant +stage-max+ #x04000000)
(defconstant +em-sh+ 42)                  ; ELF e_machine for SuperH
(defconstant +slice+ 20000)
(defconstant +no-arg+ #xFFFFFFFF)
(defconstant +overlay-span-bits+ 38)

(declaim (type sh *cpu*)
         (type u64 *ticks* *insns*)
         (type u32 *entry-pc* *boot-loaded* *opt-bios* *opt-board* *scif-chars* *powoff*)
         (type (simple-array u32 (2)) *opt-hd* *opt-hd-rw*))
(defparameter *cpu* (make-sh))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *entry-pc* #xA0000000)
(defparameter *boot-loaded* 0)
(defparameter *opt-bios* #xFFFFFFFF)
(defparameter *opt-hd* (make-array 2 :element-type 'u32 :initial-element #xFFFFFFFF))
(defparameter *opt-hd-rw* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *opt-board* 0)
(defparameter *scif-chars* 0)
(defparameter *powoff* 0)
