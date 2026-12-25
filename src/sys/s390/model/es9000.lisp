;;;; es9000.lisp - IBM ES/9000 (ESA/390) mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; IBM Enterprise System/9000 (ESA/390): 31-bit access-register architecture,
;;;; ESCON/parallel channels, 3215/3270 consoles, 1403/2540 unit record,
;;;; 3480/3490 cartridge tape, 3390 CKD DASD, and 3705 NCP
;;;; ([S370POP], [HYPERION] *(unverified)*).

(in-package :sys.s390)

(defmodel es9000 :family s390hw :role :machine
  :doc "IBM ES/9000 (ESA/390, 31-bit, ESCON/parallel CSS, 3480/3490, 3270, 1403, 3390)"
  :features (:esa390 :s370xa :ec :dat :css :ckd :c3705 :tape3420 :ibm3270 :ibm1403)
  :cpumodel #x9021
  :cpuver #x00
  :arch-mode :esa390
  :addr-bits 31
  :default-ram-mib 16
  :max-ram-mib 256
  :channels 64
  :tod-per-insn 256)
