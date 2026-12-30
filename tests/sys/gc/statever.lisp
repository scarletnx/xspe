;;;; statever.lisp - verify GameCube/Wii save state version 12 accepts matching states and refuses older ones (#4194).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc.main)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S want ~S" label got want)))

(check "state-version included in define-state"
       (not (null (member '*state-version* core::*ctil-state*)))
       t)
(check "gc-state-version is 12" gc-state-version 12)

;; bytes short of a burst wait in the write-gather pipe: they and their fill are saved
(check "the pipe's buffer and fill are in the state"
       (and (member "SYS.GC" core::*ctil-state* :test #'equal)
            (not (member 'sys.gc::*wgp-buf* core::*ctil-state-except*))
            (not (member 'sys.gc::*wgp-count* core::*ctil-state-except*)))
       t)

;; Saving writes version 12; loading a matching version-12 state passes
(machine-before-save)
(check "before-save sets *state-version* to 12" *state-version* 12)
(check "matching version 12 state is accepted" (machine-state-check 0) 0)

;; Loading a state from before ARAM moved (no *state-version* in file -> stays 0 after before-load) is refused by name
(machine-before-load)
(check "before-load resets *state-version* to 0" *state-version* 0)
(check "old version 0 state is refused" (machine-state-check 0) -4)
;; One of version 1 lacks the addresses of the disc's reader
(setq *state-version* 1)
(check "version 1 state is refused" (machine-state-check 0) -4)

;; One of version 4 has the open partition's key in it,
;; version 5 the lines of code that a recompiler had read,
;; version 6 predates HID2 in its own CPU state slot,
;; version 7 predates EXI memory card slots,
;; version 8 lacks the RVZ staging buffer's address and size,
;; version 9 predates the declarative JAudio DSP HLE state,
;; version 10 marked the kept copies by 4 KiB,
;; and version 11 has the pipe's fill as a number
(setq *state-version* 4)
(check "version 4 state is refused" (machine-state-check 0) -4)
(setq *state-version* 5)
(check "version 5 state is refused" (machine-state-check 0) -4)
(setq *state-version* 6)
(check "version 6 state is refused" (machine-state-check 0) -4)
(setq *state-version* 7)
(check "version 7 state is refused" (machine-state-check 0) -4)
(setq *state-version* 8)
(check "version 8 state is refused" (machine-state-check 0) -4)
(setq *state-version* 9)
(check "version 9 state is refused" (machine-state-check 0) -4)
(setq *state-version* 10)
(check "version 10 state is refused" (machine-state-check 0) -4)
(setq *state-version* 11)
(check "version 11 state is refused" (machine-state-check 0) -4)

;; Host load failure stays rejected
(machine-before-save)
(check "host load error stays rejected" (machine-state-check -1) -1)
