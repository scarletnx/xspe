;;;; es40.lisp - Compaq AlphaServer ES40 (21272 Tsunami/Typhoon) machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; System type 34 (Tsunami/Clipper family), ES40 variation with 21272 Cchip/Dchip/Pchip0,
;;;; DEC DEQNA/DELQA Ethernet and DEC MSCP storage controllers ([21272HRM] *(unverified)*).

(in-package :sys.clipper)

(defmodel es40 :family clipper :role :machine
  :doc "Compaq AlphaServer ES40 (EV67 + 21272 Tsunami/Typhoon + PCI/ISA + DEQNA + MSCP)"
  :features (:tsunami :typhoon :es40 :pci :i8259 :i8254 :rtc :uart :ata :vga :srm :deqna :mscp)
  :sys-type 34
  :sys-variation 7
  :default-ram-mib 256
  :max-ram-mib 2048
  :pchip0-mem #x80000000000
  :pchip0-csr #x80180000000
  :cchip-csr  #x801A0000000
  :dchip-csr  #x801B0000800
  :pci0-iack  #x801F8000000
  :pci0-io    #x801FC000000
  :pci0-cfg   #x801FE000000)
