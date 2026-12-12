;;;; model.lisp - which console this area is built for: the GameCube here; a machine on it sets its own.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine built on src/sys/gc (XSPE_MACHINE_BASE) gives its own model file
;;;; in XSPE_GC_MODEL, loaded right after the package (the Wii's:
;;;; src/sys/wii/model.lisp). +GC-WII+ 1 enables Broadway/Hollywood additions
;;;; (729 MHz clock, 64 MiB MEM2, Hollywood MMIO and IPC).
(in-package :sys.gc)

(defconstant +gc-wii+ 0)                ; 0 the GameCube (Gekko/Flipper), 1 the Wii (Broadway/Hollywood)
