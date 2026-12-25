;;;; trinity.lisp - Xbox 360 Trinity (2010 Xbox 360 S motherboard) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; First Xbox 360 S ("Slim") motherboard ("Trinity", 2010): 45 nm XCGPU integrating the
;;;; tri-core Xenon CPU, Xenos GPU and eDRAM on one package, external HANA scaler with HDMI,
;;;; 16 MiB small-block NAND + optional 4 GiB internal USB flash module, 135 W PSU
;;;; ([FREE60]; SMC version / Southbridge rev *(unverified: from [XENON-EMU])*).

(in-package :sys.x360.hw)

(defmodel trinity :family x360hw :role :machine
  :doc "Xbox 360 Trinity (2010): 45nm XCGPU, HANA with HDMI, 16 MiB NAND, Xbox 360 S"
  :features (:hana :hdmi :xcgpu :small-block-nand :psu-135w :slim)
  :board-id 5
  :smc-major 5
  :smc-minor 12
  :has-hdmi 1
  :nand-mb 16
  :big-block 0
  :has-emmc 0
  :integrated-hana 0
  :sb-rev #x05
  :xenos-rev #x05
  :cb-ver 9231)
