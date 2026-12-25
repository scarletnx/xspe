;;;; ibm4341.lisp - IBM 4341 Processor machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; IBM 4341 mid-range System/370 processor: 24-bit EC/BC with DAT and ECPS:VM,
;;;; up to 16 MiB main storage, 6 channels, 3215/3270, 2540/1403 unit record,
;;;; 3420 tape, and 3350/3375 CKD DASD ([S370POP], [HYPERION] *(unverified)*).

(in-package :sys.s390)

(defmodel ibm4341 :family s390hw :role :machine
  :doc "IBM 4341 Processor (S/370 EC/BC + DAT, 6 channels, 3215/3270, 2540/1403, 3420, 3375)"
  :features (:s370 :ec :bc :dat :css :ckd :c3705 :tape3420 :ibm3270 :ibm1403)
  :cpumodel #x4341
  :cpuver #xFF
  :arch-mode :s370
  :addr-bits 24
  :default-ram-mib 8
  :max-ram-mib 16
  :channels 6
  :tod-per-insn 2048)
