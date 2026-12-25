;;;; xenon.lisp - Xbox 360 Xenon (2005 launch motherboard) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Original 2005 Xbox 360 motherboard ("Xenon"): 90 nm IBM Xenon CPU, 90 nm ATI
;;;; Xenos GPU + 90 nm eDRAM, ANA analog video encoder (no HDMI), 16 MiB small-block
;;;; NAND flash (512 B data + 16 B spare, 16 KiB erase block), 203 W PSU ([FREE60];
;;;; SMC version / Southbridge rev *(unverified: from [XENON-EMU])*).

(in-package :sys.x360.hw)

(defmodel xenon :family x360hw :role :machine
  :doc "Xbox 360 Xenon (2005): 90nm CPU/GPU, ANA video encoder, no HDMI, 16 MiB small-block NAND"
  :features (:ana :small-block-nand :psu-203w :fat)
  :board-id 1
  :smc-major 1
  :smc-minor 92
  :has-hdmi 0
  :nand-mb 16
  :big-block 0
  :has-emmc 0
  :integrated-hana 0
  :sb-rev #x01
  :xenos-rev #x01
  :cb-ver 1921)
