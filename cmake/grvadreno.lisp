;;;; grvadreno.lisp - print grv's plans and fusions on ir3's forms (src/isel/grvrules.lisp; cmake/isplans.cmake runs it).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(grv-dump-host-plans :adreno (isel-host :ir3-scalar) 'define-grvadreno-plans)
