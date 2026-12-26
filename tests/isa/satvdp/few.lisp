;; few.lisp - how many random drawings satvdp_draw compares when it is evaluated; lowered, it draws more (draw.lisp)
;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :cl-user)
(eval-when (:compile-toplevel :load-toplevel :execute) (defparameter *satvdp-states* 40))
