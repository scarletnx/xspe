;;;; jasper.lisp - Xbox 360 Jasper (2008 65 nm CPU/GPU motherboard) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Fifth Xbox 360 motherboard ("Jasper", late 2008): 65 nm Xenon CPU, 65 nm Xenos GPU,
;;;; 80 nm eDRAM, HANA video encoder with HDMI, 16 MiB small-block or 256/512 MiB big-block
;;;; NAND (128 KiB erase block; defaults to 64 MiB big-block controller geometry here), 150 W PSU
;;;; ([FREE60]; SMC version / Southbridge rev *(unverified: from [XENON-EMU])*).

(in-package :sys.x360.hw)

(defmodel jasper :family x360hw :role :machine
  :doc "Xbox 360 Jasper (2008): 65nm CPU/GPU, HANA with HDMI, 256 MiB big-block NAND"
  :features (:hana :hdmi :big-block-nand :psu-150w :fat)
  :board-id 4
  :smc-major 4
  :smc-minor 32
  :has-hdmi 1
  :nand-mb 256
  :big-block 1
  :has-emmc 0
  :integrated-hana 0
  :sb-rev #x04
  :xenos-rev #x04
  :cb-ver 6754)
