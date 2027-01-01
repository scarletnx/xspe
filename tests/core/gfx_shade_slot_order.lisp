;;;; gfx_shade_slot_order.lisp - src/core/gfx/gfx.lisp defines SHADE-SLOT before
;;;; gfx-so-decode-hw-attr expands (gfx-code shade-slot ...), without needing shade.lisp
;;;; loaded yet (#5359: ECL oracle eager macroexpansion order).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun check-attr (label attr want-kind want-idx want-comp)
  (multiple-value-bind (k idx comp) (gfx-so-decode-hw-attr attr)
    (if (and (= k want-kind) (= idx want-idx) (= comp want-comp))
        (format t "ok ~A (~D ~D ~D)~%" label k idx comp)
        (error "FAIL ~A: got (~D ~D ~D), want (~D ~D ~D)"
               label k idx comp want-kind want-idx want-comp))))

(check-attr "position"      #x1D (gfx-code shade-slot position)      0 1)
(check-attr "point-size"    #x1B (gfx-code shade-slot point-size)    0 0)
(check-attr "varying"       #x25 (gfx-code shade-slot varying)       1 1)
(check-attr "clip-distance" #xB2 (gfx-code shade-slot clip-distance) 2 0)
(check-attr "skip"          #xFF #xFF #xFF #xFF)
