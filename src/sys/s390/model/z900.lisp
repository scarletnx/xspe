;;;; z900.lisp - IBM zSeries / z/Architecture mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; IBM eServer zSeries 900 (2064, z/Architecture): 64-bit addressing, FICON/ESCON
;;;; channel subsystem, 3215/3270 consoles, 1403/2540 unit record, 3480/3490
;;;; cartridge tape, 3390 CKD DASD, and 3705 NCP ([S370POP], [HYPERION] *(unverified)*).

(in-package :sys.s390)

(defmodel z900 :family s390hw :role :machine
  :doc "IBM zSeries 900 (z/Architecture 64-bit, CSS, 3480/3490, 3270, 1403, 3390)"
  :features (:zarch :esa390 :ec :dat :css :ckd :c3705 :tape3420 :ibm3270 :ibm1403)
  :cpumodel #x2064
  :cpuver #x00
  :arch-mode :zarch
  :addr-bits 64
  :default-ram-mib 16
  :max-ram-mib 256
  :channels 256
  :tod-per-insn 128)
