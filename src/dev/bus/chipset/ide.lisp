;;;; ide.lisp - the PCI and VLB IDE controllers PC boards carry beside their chipsets: their configuration registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Facts of 86Box's models of these chips ([86BOX] src/disk/hdc_ide_cmd640.c, hdc_ide_rz1000.c, commit 3434f88); the
;;;; channels themselves are the board's (src/dev/storage/ata), at the usual ports.

(in-package :dev.bus.chipset)

;; CMD's PCI-0640B; timing registers from 51h on
(defchip (:ide-cmd640-pci :ide-cmd640-pci-single-channel)
  :pci (:ide 0
     (0 (#x00 #x00 #x00 #x95) (#x01 #x01 #x00 #x10) (#x02 #x02 #x00 #x40) (#x03 #x03 #x00 #x06) (#x04 #x04 #x41 #x01)
      (#x05 #x05 #xFE #x00) (#x06 #x06 #x00 #x00 #xFF) (#x07 #x07 #x06 #x02 #x81) (#x08 #x08 #x00 #x02) (#x09 #x09 #x05 #x0A)
      (#x0A #x0B #x00 #x01) (#x0C #x0F #x00 #x00) (#x10 #x10 #xF8 #xF1) (#x11 #x11 #xFF #x01) (#x12 #x13 #x00 #x00)
      (#x14 #x14 #xFC #xF5) (#x15 #x15 #xFF #x03) (#x16 #x17 #x00 #x00) (#x18 #x18 #xF8 #x71) (#x19 #x19 #xFF #x01)
      (#x1A #x1B #x00 #x00) (#x1C #x1C #xFC #x75) (#x1D #x1D #xFF #x03) (#x1E #x3B #x00 #x00) (#x3C #x3C #xFF #x14)
      (#x3D #x3D #x00 #x01) (#x3E #x4F #x00 #x00) (#x50 #x50 #x00 #x42) (#x51 #x58 #xFF #x00) (#x59 #x59 #xFF #x40)
      (#x5A #x5B #xFF #x00) (#x5C #xFF #x00 #x00))))

(defchip (:ide-cmd640-pci-legacy-only :ide-cmd640-pci-single-channel-legacy-only)
  :pci (:ide 0
     (0 (#x00 #x00 #x00 #x95) (#x01 #x01 #x00 #x10) (#x02 #x02 #x00 #x40) (#x03 #x03 #x00 #x06) (#x04 #x04 #x41 #x01)
      (#x05 #x05 #xFE #x00) (#x06 #x06 #x00 #x00 #xFF) (#x07 #x07 #x06 #x02 #x81) (#x08 #x08 #x00 #x02) (#x09 #x09 #x00 #x00)
      (#x0A #x0B #x00 #x01) (#x0C #x3B #x00 #x00) (#x3C #x3C #xFF #x14)
      (#x3D #x3D #x00 #x01) (#x3E #x4F #x00 #x00) (#x50 #x50 #x00 #x02) (#x51 #x58 #xFF #x00) (#x59 #x59 #xFF #x40)
      (#x5A #x5B #xFF #x00) (#x5C #xFF #x00 #x00))))

;; the same chip on the VESA local bus: its registers behind ports 78h and 7Ch
(defchip (:ide-cmd640-vlb :ide-cmd640-vlb-pri)
  :index (#x78 #x7C
     (0 :rest 0 (#x04 #x04 #x00 #x01) (#x50 #x50 #x00 #x22) (#x51 #x58 #xFF #x00) (#x59 #x59 #xFF #x40) (#x5A #x5B #xFF #x00))))

;; PC Technology's RZ1000
(defchip (:ide-rz1000-pci :ide-rz1000-pci-single-channel)
  :pci (:ide 0
     (0 (#x00 #x00 #x00 #x42) (#x01 #x01 #x00 #x10) (#x02 #x02 #x00 #x00) (#x03 #x03 #x00 #x10) (#x04 #x04 #x41 #x00)
      (#x05 #x06 #x00 #x00) (#x07 #x07 #x00 #x02 #x80) (#x08 #x08 #x00 #x02) (#x09 #x09 #x00 #x00) (#x0A #x0B #x00 #x01)
      (#x0C #x0F #x00 #x00) (#x10 #x10 #x00 #xF1) (#x11 #x11 #x00 #x01) (#x12 #x13 #x00 #x00) (#x14 #x14 #x00 #xF5)
      (#x15 #x15 #x00 #x03) (#x16 #x3F #x00 #x00) (#x40 #x4F #xFF #x00) (#x50 #xFF #x00 #x00))))
