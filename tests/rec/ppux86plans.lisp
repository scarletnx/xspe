;;;; ppux86plans.lisp - rec_bytes_ppu and rec_spillsat_ppu's plans (PPU -> x86-64, auto pair "ppcx86"), sharded ahead.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after XSPE_ISEL_PPCX86 by rec_bytes_ppu, rec_spillsat_ppu and their parallel search fixtures
;;;; (tests/rec/tests.cmake): each shard populates XSPE_SEARCH_CACHE under the same %input-digest keys, without
;;;; loading SPU or SPIR-V. Options match cmake/pairplans.cmake's XSPE_AUTO_PAIR_OPTS_ppcx86 (:strategy :best
;;;; :narrow-scalar t).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (run-sharded-plans
   (list (list :key "ppcx86" :what "ppu -> x86, every instruction" :isa 'isa.ppc::ppu :parts 8 :auto t
               :strategy :best :narrow-scalar t :var '*ppcx86-auto*
               :search (lambda (part parts cache-file)
                         (auto-pair-plans "ppu -> x86, every instruction" 'isa.ppc::ppu (isel-host :x86)
                                          :part part :parts parts :strategy :best :narrow-scalar t
                                          :cache-file cache-file))))))
