;;;; b160l.lisp - HP Visualize B160L (32-bit PA-RISC 1.1, Lasi/Dino/Artist) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map: Lasi 0xFFD00000, Dino 0xFFF80000, Artist 0xF8100000, firmware 0xF0000000
;;;; per [HP-LASI], [HP-DINO], and [QEMU-HPPA] *(unverified)*.

(in-package :sys.parisc)

(defmodel b160l :family parisc :role :machine
  :doc "HP Visualize B160L (32-bit PA-RISC 1.1: Lasi, Dino PCI, Artist/VGA, SeaBIOS-hppa)"
  :features (:pa11 :lasi :dino :artist :vga :ps2 :uart :seabios-hppa)
  :addr-bits 32
  :default-ram-mib 256
  :max-ram-mib 3840
  :fw-addr #xF0000000
  :lasi-base #xFFD00000
  :dino-base #xFFF80000
  :artist-base #xF8100000
  :astro-base 0
  :elroy-base 0)
