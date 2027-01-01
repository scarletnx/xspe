;;;; mopcore.lisp - entry points for lowering src/rec/mopsolv.lisp once into mopsolv_core_objs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(define-entry mop-random-entry "mop_random" (bits)
  (declare (type u32 bits))
  (the u64 (mop-random bits)))

(define-entry mop-solve-entry "mop_solve_run" ()
  (mop-solve-run)
  nil)
