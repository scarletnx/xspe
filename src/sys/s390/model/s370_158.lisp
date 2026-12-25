;;;; s370_158.lisp - IBM System/370 Model 158 machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; System/370 Model 158: 24-bit EC/BC modes with DAT, up to 6 MiB main
;;;; storage, block/byte multiplexer channels, 3215 console, 3270 local
;;;; terminals, 2540/1403 unit record, 3420 tape, and 3330/3350 DASD
;;;; ([S370POP], [HYPERION] *(unverified)*).

(in-package :sys.s390)

(defmodel s370-158 :family s390hw :role :machine
  :doc "IBM System/370 Model 158 (24-bit EC/BC + DAT, 3215/3270, 2540/1403, 3420, 3330/3350)"
  :features (:s370 :ec :bc :dat :css :ckd :c3705 :tape3420 :ibm3270 :ibm1403)
  :cpumodel #x0158
  :cpuver #xFF
  :arch-mode :s370
  :addr-bits 24
  :default-ram-mib 4
  :max-ram-mib 16
  :channels 6
  :tod-per-insn 2048)
