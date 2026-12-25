;;;; virt.lisp - m68k 68040 Virt machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map and 6x Goldfish PIC / TTY / RTC / 128 VirtIO-MMIO layout follow
;;;; QEMU's hw/m68k/virt.c *(unverified)* [QEMU].

(in-package :sys.virt.m68k)

(defmodel virt :family virt_m68k :role :machine
  :doc "m68k Virt (MC68040, 6x Goldfish PIC, Goldfish TTY, Goldfish RTC, VirtCtrl, 128 VirtIO-MMIO)"
  :features (:m68040 :gf-pic :gf-tty :gf-rtc :virtctrl :virtio-mmio :bootinfo)
  :ram-base #x00000000
  :ram-default-mib 128
  :gf-pic-base #xFF000000
  :gf-pic-count 6
  :gf-pic-stride #x1000
  :gf-rtc-base #xFF006000
  :gf-tty-base #xFF008000
  :ctrl-base #xFF009000
  :virtio-base #xFF010000
  :virtio-stride #x200
  :virtio-count 128)
