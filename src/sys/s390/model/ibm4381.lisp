;;;; ibm4381.lisp - IBM 4381 Processor machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; IBM 4381 processor (S/370 and 370-XA): 24/31-bit addressing, up to 64 MiB
;;;; main storage, 12 channels, 3215/3270, 2540/1403 unit record, 3420/3480
;;;; tape, 3380 CKD DASD, and 3705 NCP ([S370POP], [HYPERION] *(unverified)*).

(in-package :sys.s390)

(defmodel ibm4381 :family s390hw :role :machine
  :doc "IBM 4381 Processor (S/370 & 370-XA, 12 channels, 3215/3270, 2540/1403, 3420/3480)"
  :features (:s370 :s370xa :ec :bc :dat :css :ckd :c3705 :tape3420 :ibm3270 :ibm1403)
  :cpumodel #x4381
  :cpuver #xFF
  :arch-mode :s370xa
  :addr-bits 31
  :default-ram-mib 16
  :max-ram-mib 64
  :channels 12
  :tod-per-insn 1024)
