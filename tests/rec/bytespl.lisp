;;;; bytespl.lisp - rec_bytes_ppu's plans (PPU -> x86 and SPU -> x86), sharded ahead of recplans.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs ahead of src/isel/recplans.lisp in rec_bytes_ppu, rec_spillsat_ppu and their parallel search
;;;; fixtures (tests/rec/tests.cmake) so both auto pairs search in 4 balanced shards into XSPE_SEARCH_CACHE.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (run-sharded-plans
   (list (list :key "ppcx86" :what "ppu -> x86, every instruction" :isa 'isa.ppc::ppu :parts 4 :auto t
               :strategy :best :narrow-scalar t :var '*ppcx86-auto*
               :search (lambda (part parts cache-file)
                         (auto-pair-plans "ppu -> x86, every instruction" 'isa.ppc::ppu (isel-host :x86)
                                          :part 0 :parts 1 :strategy :best :narrow-scalar t
                                          :names (insn-balanced-part-names 'isa.ppc::ppu part parts nil #'insn-canon)
                                          :cache-file cache-file)))
         (list :key "spux86" :what "spu -> x86, every instruction" :isa 'isa.spu::spu :parts 4 :auto t
               :strategy :best :limit 3600 :var '*spux86-auto*
               :search (lambda (part parts cache-file)
                         (auto-pair-plans "spu -> x86, every instruction" 'isa.spu::spu (isel-host :x86)
                                          :part 0 :parts 1 :strategy :best :limit 3600
                                          :names (insn-balanced-part-names 'isa.spu::spu part parts nil #'insn-canon)
                                          :cache-file cache-file))))))
