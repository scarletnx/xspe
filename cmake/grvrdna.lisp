;;;; grvrdna.lisp - print grv's plans and fusions on RDNA 2's forms (src/isel/grvrules.lisp; cmake/isplans.cmake runs it).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(grv-dump-host-plans :rdna (isel-host :rdna-grv) 'define-grvrdna-plans)
