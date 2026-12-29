;;;; noscreen.lisp - a lowered test's program has no screen: the host's screen and file calls answer 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(defhost-bodies ("HOST-SCR-" "HOST-FS-") :signed 0 :unsigned 0)
