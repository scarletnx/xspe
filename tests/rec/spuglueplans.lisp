;;;; spuglueplans.lisp - sharded SPU -> x86-64 plan search for spuglue.lisp, loaded right after isel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after XSPE_ISEL_SPUX86 (before src/rec/) by rec_spuenc, rec_bytes_spu, rec_spillsat,
;;;; rec_spuvec and their 4-part search fixtures so edits to src/rec/ do not invalidate the cached
;;;; SPU -> x86-64 search digests.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (boundp '*spu-glue-tilings*)
    (set '*spu-glue-tilings* nil))
  (defparameter *spu-glue-sharded-ready*
    (or (and (symbol-value '*spu-glue-tilings*) t)
        (run-sharded-plans
         (list (list :key "spux86" :what "SPU -> x86-64" :isa 'isa.spu::spu :parts 4
                     :var '*spu-glue-tilings*
                     :search (lambda (part parts)
                               (auto-pair-search 'isa.spu::spu :x86 :part part :parts parts))))))))
