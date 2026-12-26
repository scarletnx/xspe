;;;; y2r_hook.lisp - before src/sys/ctr/y2r.lisp: its calls of the pixel's executor go to what y2r_plant.lisp defines.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pica)

(declaim (notinline y2rpx-step))
