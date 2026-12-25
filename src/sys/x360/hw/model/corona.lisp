;;;; corona.lisp - Xbox 360 Corona (2011 Xbox 360 S/E motherboard) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Second Xbox 360 S / Xbox 360 E motherboard ("Corona", 2011): 45 nm XCGPU, KSB
;;;; southbridge integrating the HANA video scaler/clock generator (no external HANA chip),
;;;; HDMI output, 16 MiB NAND or 4 GiB eMMC flash, 120 W PSU
;;;; ([FREE60]; SMC version / Southbridge rev *(unverified: from [XENON-EMU])*).

(in-package :sys.x360.hw)

(defmodel corona :family x360hw :role :machine
  :doc "Xbox 360 Corona (2011): 45nm XCGPU, integrated KSB/HANA with HDMI, 16 MiB NAND / 4 GiB eMMC"
  :features (:integrated-hana :hdmi :xcgpu :emmc-capable :psu-120w :slim)
  :board-id 6
  :smc-major 6
  :smc-minor 20
  :has-hdmi 1
  :nand-mb 16
  :big-block 0
  :has-emmc 1
  :integrated-hana 1
  :sb-rev #x06
  :xenos-rev #x06
  :cb-ver 13182)
