;;;; spux86plans.lisp - sharded SPU -> x86-64 auto-pair plans ("spux86"), loaded right after isel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after XSPE_ISEL_SPUX86 (before src/rec/) by rec_spuchan and its 4-part search
;;;; fixtures, matching DEFINE-AUTO-PAIR "spux86" (:strategy :best :limit 3600) so shards populate
;;;; XSPE_SEARCH_CACHE in parallel and edits to src/rec/ reuse the cached plans.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (run-sharded-plans
   (list (list :key "spux86" :what "spu -> x86, every instruction" :isa 'isa.spu::spu :parts 4 :auto t
               :strategy :best :limit 3600 :var '*spux86-auto*
               :search (lambda (part parts cache-file)
                         (auto-pair-plans "spu -> x86, every instruction" 'isa.spu::spu (isel-host :x86)
                                          :part part :parts parts :strategy :best :limit 3600
                                          :cache-file cache-file))))))
