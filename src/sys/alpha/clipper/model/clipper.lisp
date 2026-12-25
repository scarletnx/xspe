;;;; clipper.lisp - DEC/Compaq DP264 Clipper (21272 Tsunami/Typhoon) machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; System type 34 (Tsunami/DP264), variation 7 (Clipper) and 43-bit I/O space base
;;;; 0x80000000000 per [21272HRM] and [QEMU] hw/alpha/dp264.c & typhoon.c *(unverified)*.

(in-package :sys.clipper)

(defmodel clipper :family clipper :role :machine
  :doc "DEC/Compaq Alpha Clipper (EV67 + 21272 Tsunami/Typhoon + PCI/ISA + DEQNA + MSCP)"
  :features (:tsunami :typhoon :pci :i8259 :i8254 :rtc :uart :ata :vga :srm :deqna :mscp)
  :sys-type 34
  :sys-variation 7
  :default-ram-mib 128
  :max-ram-mib 2048
  :pchip0-mem #x80000000000
  :pchip0-csr #x80180000000
  :cchip-csr  #x801A0000000
  :dchip-csr  #x801B0000800
  :pci0-iack  #x801F8000000
  :pci0-io    #x801FC000000
  :pci0-cfg   #x801FE000000)
