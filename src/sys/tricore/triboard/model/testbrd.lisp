;;;; testbrd.lisp - QEMU's TriCore testboard (tricore_testboard).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [QEMU-TRICORE] hw/tricore/tricore_testboard.c and tricore_testdevice.c:
;;;; six RAMs, and a device whose 32-bit store ends the machine with the
;;;; stored value as exit status. QEMU's CPU here is the TC1796 (TC1.3)
;;;; unless -cpu says otherwise; its own tests run with -cpu tc37x, TC1.6.2,
;;;; which is this model's.

(in-package :sys.tribrd)

(defmodel testbrd :family tribrd :role :machine
  :doc "QEMU's tricore_testboard: 2 MiB code and 4 MiB data RAM, 48 KiB each inside, PCP RAM, test device; TC1.6.2"
  :features (:testbrd)
  :clock-hz 200000000
  :code-size #x00200000
  :chip-id 0)
