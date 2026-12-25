;;;; tc277.lisp - Infineon AURIX TC277 TFT Application Kit (KIT_AURIX_TC277_TFT) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [TC27XUM] (4 MiB PFLASH0+PFLASH1 at #x80000000/#xA0000000,
;;;; 384 KiB DFLASH0 at #xAF000000, 32 KiB Boot ROM at #x8FFF8000/#xAFFF8000,
;;;; 32 KiB LMU at #x90000000/#xB0000000, 112 KiB CPU0 DSPR at #x70000000,
;;;; 24 KiB CPU0 PSPR at #x70100000, STM0, ASCLIN0, SCU, IR). QEMU
;;;; KIT_AURIX_TC277_TFT board alias *(unverified)* ([QEMU]).

(in-package :sys.tribrd)

(defmodel tc277 :family tribrd :role :machine
  :doc "Infineon AURIX TC277 TFT Kit (KIT_AURIX_TC277_TFT): 4 MiB PFLASH, DFLASH, DSPR/PSPR, LMU, STM/ASCLIN/SCU/IR"
  :features (:tc277 :aurix :stm :asclin :scu :ir :pflash1)
  :clock-hz 200000000
  :pflash-size #x00400000
  :dflash-size #x00060000
  :lmu-size #x00008000
  :dspr-size #x0001C000
  :pspr-size #x00006000
  :chip-id #x00002770
  :default-entry #x80000000)
