;;;; falcon.lisp - Xbox 360 Falcon (2007 65 nm CPU motherboard) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Third Xbox 360 motherboard ("Falcon", late 2007): 65 nm Xenon CPU, 90 nm Xenos GPU
;;;; (80 nm eDRAM), HANA video encoder with HDMI, 16 MiB small-block NAND, 175 W PSU
;;;; ([FREE60]; SMC version / Southbridge rev *(unverified: from [XENON-EMU])*).

(in-package :sys.x360.hw)

(defmodel falcon :family x360hw :role :machine
  :doc "Xbox 360 Falcon (2007): 65nm CPU, 90nm GPU, HANA with HDMI, 16 MiB small-block NAND"
  :features (:hana :hdmi :small-block-nand :psu-175w :fat)
  :board-id 3
  :smc-major 3
  :smc-minor 61
  :has-hdmi 1
  :nand-mb 16
  :big-block 0
  :has-emmc 0
  :integrated-hana 0
  :sb-rev #x03
  :xenos-rev #x03
  :cb-ver 5774)
