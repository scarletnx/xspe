;;;; testbrd.lisp - QEMU TriCore TestBoard (tricore_testboard) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map and sizing match QEMU tricore_testboard *(unverified)* ([QEMU])
;;;; with Infineon TC27x-compatible STM0, ASCLIN0, SCU and IR peripherals
;;;; ([TC27XUM]).

(in-package :sys.tribrd)

(defmodel testbrd :family tribrd :role :machine
  :doc "TriCore TestBoard (tricore_testboard): 2 MiB PFLASH, 1 MiB DFLASH, 2 MiB LMU, DSPR/PSPR, STM/ASCLIN/SCU/IR"
  :features (:testbrd :stm :asclin :scu :ir)
  :clock-hz 200000000
  :pflash-size #x00200000
  :dflash-size #x00100000
  :lmu-size #x00200000
  :dspr-size #x0001C000
  :pspr-size #x00006000
  :chip-id #x00002700
  :default-entry #x80000000)
