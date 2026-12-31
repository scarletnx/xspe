;;;; statever.lisp - a PSP state from before the VFPU's prefixes had slots of their own is refused by name: loaded,
;;;; its prefixes would be in vfc's unused words and the slots would hold none.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.psp.main)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S want ~S" label got want)))

(check "the version is in the state" (not (null (member '*state-version* core::*ctil-state*))) t)
(machine-before-save)
(check "a state saved now is accepted" (machine-state-check 0) 0)
(machine-before-load)                   ; a file without a version leaves it at 0
(check "a state from before is refused" (machine-state-check 0) -4)
(setq *state-version* 1)
(check "a state with the prefixes in vfc is refused" (machine-state-check 0) -4)
(setq *state-version* 2)
(check "a state with the singles by their numbers is refused" (machine-state-check 0) -4)
(setq *state-version* 3)
(check "a state without the GE queue is refused" (machine-state-check 0) -4)
(check "a host load error stays" (machine-state-check -1) -1)
