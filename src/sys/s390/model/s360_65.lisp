;;;; s360_65.lisp - IBM System/360 Model 65 machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; System/360 Model 65: 24-bit basic-control (BC) architecture, up to 1 MiB
;;;; core storage (or 2 MiB LCS), selector and byte-multiplexer channels,
;;;; 3215/1052 console, 2540 card reader/punch, 1403 printer, 2400/3420 tape,
;;;; and 2314 CKD DASD ([S370POP], [SIMH] *(unverified)*).

(in-package :sys.s390)

(defmodel s360-65 :family s390hw :role :machine
  :doc "IBM System/360 Model 65 (24-bit BC, selector/multiplexer channels, 1052/2540/1403/2400)"
  :features (:s360 :bc :css :ckd :tape3420 :ibm3270 :ibm1403)
  :cpumodel #x0065
  :cpuver #x00
  :arch-mode :s360
  :addr-bits 24
  :default-ram-mib 1
  :max-ram-mib 16
  :channels 7
  :tod-per-insn 4096)
