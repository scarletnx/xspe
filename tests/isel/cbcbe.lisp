;; The C bitcode of a big-endian target (:cbc-be, cbcbemodel.lisp) on a big-endian host: each access of memory by its
;; cheapest plan, with its cost, the host's instructions and the prover's verdict. A load and a store, the ordered ones
;; too, is one instruction of the host's; a byte-reversed one would show here. (An atomic operation's plan is that of
;; one thread: cbcaot writes those by the host's reservation, emitppc.lisp.)
;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)

(defun print-memory (host)
  (let ((isel (isel-host host)))
    (loop for (n . variants) in (cbc-host-search host (loop for i in (isa-insn-list 'isa.cbc::cbc)
                                                            when (mentions-p (insn-body i) '(mem set-mem)) collect (insn-name i)))
          do (let ((best (first (sort (copy-list variants) #'< :key #'first))))
               (if best
                   (format t "~(~A~) ~D~{ ~(~A~)~} ~(~A~)~%" (symbol-name n) (first best)
                           (mapcan (lambda (w) (plan-ops (cdr w))) (third best))
                           (first (prove-guest-variant 'isa.cbc::cbc isel n best)))
                   (format t "~(~A~) no plan~%" (symbol-name n)))))))

(print-memory :ppc)
