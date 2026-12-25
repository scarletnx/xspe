;;;; c3700.lisp - HP Visualize C3700 (64-bit PA-RISC 2.0, Astro/Elroy/SuperIO) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map: Astro 0xFED00000, Elroy0..3 0xFED30000..0xFED38000, firmware 0xF0000000
;;;; (sign-extended 64-bit I/O space 0xFFFFFFFFFxxxxxxx) per [HP-ASTRO] and [QEMU-HPPA] *(unverified)*.

(in-package :sys.parisc)

(defmodel c3700 :family parisc :role :machine
  :doc "HP Visualize C3700 (64-bit PA-RISC 2.0: Astro, Elroy PCI, SuperIO, SeaBIOS-hppa)"
  :features (:pa20 :astro :elroy :superio :i8259 :vga :ps2 :uart :seabios-hppa)
  :addr-bits 64
  :default-ram-mib 512
  :max-ram-mib 3840
  :fw-addr #xF0000000
  :lasi-base 0
  :dino-base 0
  :artist-base 0
  :astro-base #xFED00000
  :elroy-base #xFED30000)
