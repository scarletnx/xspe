;;;; ibm3081.lisp - IBM 3081 Processor Complex machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; IBM 3081 (370-XA / S/370 dual-mode mainframe): 31-bit extended
;;;; architecture capability, channel subsystem (up to 24 channels), 3215/3270,
;;;; 1403/2540 unit record, 3420/3480 tape, 3380 CKD DASD, and 3705 NCP
;;;; ([S370POP], [HYPERION] *(unverified)*).

(in-package :sys.s390)

(defmodel ibm3081 :family s390hw :role :machine
  :doc "IBM 3081 Processor Complex (S/370 & 370-XA, 24 channels, 3420/3480, 3270, 1403, 3380)"
  :features (:s370 :s370xa :ec :dat :css :ckd :c3705 :tape3420 :ibm3270 :ibm1403)
  :cpumodel #x3081
  :cpuver #xFD
  :arch-mode :s370xa
  :addr-bits 31
  :default-ram-mib 16
  :max-ram-mib 64
  :channels 24
  :tod-per-insn 512)
