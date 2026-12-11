;;;; r3kc60.lisp - the R3000A on the CDC 6600 through the generic pair (r3khost.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(print-r3k-on "r3000a -> cdc6600" (c60-host 'isa.cdc60::cdc6600))
