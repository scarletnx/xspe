;;;; ibm3033.lisp - IBM 3033 Processor Complex machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; IBM 3033 (default S/370 machine model matching Hercules/TK4-): 24-bit
;;;; EC/BC with DAT, up to 16 MiB main storage, 12-16 channels, 3215 console,
;;;; 3270 local terminals, 2540/3505/3525/1403 unit record, 3420 tape,
;;;; 3350/3380 DASD, and 3705 NCP ([S370POP], [HYPERION] *(unverified)*).

(in-package :sys.s390)

(defmodel ibm3033 :family s390hw :role :machine
  :doc "IBM 3033 Processor Complex (S/370 EC/BC + DAT, 16 MiB, 3215/3270, 1403/2540, 3420, 3705)"
  :features (:s370 :ec :bc :dat :css :ckd :c3705 :tape3420 :ibm3270 :ibm1403)
  :cpumodel #x3033
  :cpuver #xFD
  :arch-mode :s370
  :addr-bits 24
  :default-ram-mib 16
  :max-ram-mib 16
  :channels 16
  :tod-per-insn 1024)
