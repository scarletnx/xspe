;;;; hook.lisp - before ref.lisp: its calls of the rasterizer's executors go to what plant.lisp defines.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.gxm)

(declaim (notinline ras-set-step ras-row-step ras-pix-step))
