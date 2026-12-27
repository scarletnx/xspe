;;;; r59ppcpl.lisp - rec_r5900_ppc's plans (R5900 -> PPC64, auto pair "mipsppc"), sharded ahead of src/rec/.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after XSPE_ISEL_MIPSPPC in rec_r5900_ppc and its 4 parallel search fixtures
;;;; (tests/rec/tests.cmake) so all shards share identical %input-digest keys in XSPE_SEARCH_CACHE.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (run-sharded-plans
         (list (list :key "mipsppc" :what "r5900 -> ppc, every instruction" :isa 'isa.mips::r5900 :parts 4 :auto t
                     :var '*mipsppc-auto*
                     :search (lambda (part parts cache-file)
                               (auto-pair-plans "r5900 -> ppc, every instruction" 'isa.mips::r5900 (isel-host :ppc)
                                                :part 0 :parts 1
                                                :names (insn-balanced-part-names 'isa.mips::r5900 part parts nil #'insn-canon)
                                                :cache-file cache-file)))))
    (setq *mipsppc-auto*
          (cons (mapcar (lambda (e) (list* (first e) 'isa.mips::r5900 (cdr e))) (car *mipsppc-auto*))
                (mapcar (lambda (e) (list (first e) 'isa.mips::r5900 (second e))) (cdr *mipsppc-auto*))))))
