;;;; zephyr.lisp - Xbox 360 Zephyr (2007 Elite motherboard) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Second Xbox 360 motherboard ("Zephyr", 2007 Elite): 90 nm CPU, 90 nm GPU,
;;;; HANA video encoder/scaler with HDMI 1.2 output, 16 MiB small-block NAND,
;;;; 203 W PSU ([FREE60]; SMC version / Southbridge rev *(unverified: from [XENON-EMU])*).

(in-package :sys.x360.hw)

(defmodel zephyr :family x360hw :role :machine
  :doc "Xbox 360 Zephyr (2007): 90nm CPU/GPU, HANA video encoder with HDMI, 16 MiB small-block NAND"
  :features (:hana :hdmi :small-block-nand :psu-203w :fat)
  :board-id 2
  :smc-major 2
  :smc-minor 31
  :has-hdmi 1
  :nand-mb 16
  :big-block 0
  :has-emmc 0
  :integrated-hana 0
  :sb-rev #x02
  :xenos-rev #x02
  :cb-ver 4578)
