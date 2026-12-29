;;;; tc277.lisp - Infineon AURIX TC277 TriBoard (QEMU's KIT_AURIX_TC277_TRB).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The memories are [QEMU-TRICORE] hw/tricore/tc27x_soc.c's; the devices,
;;;; the clock and the chip id [TC27XUM]'s *(unverified: from memory)*. The
;;;; chip has three CPUs: only CPU0 runs here, as in QEMU, and the others'
;;;; memories are RAM.

(in-package :sys.tribrd)

(defmodel tc277 :family tribrd :role :machine
  :doc "Infineon AURIX TC277 TriBoard, CPU0 (TC1.6.1): 4 MiB PFLASH, DFLASH, LMU, EMEM, STM0, ASCLIN0, SCU, IR"
  :features (:aurix)
  :clock-hz 200000000
  :code-size #x00400000
  :chip-id #x00002770)
