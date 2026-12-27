;;;; workers.lisp - the SPU's plans searched in 4 workers (ctil --workers 4) and in ctil alone.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GUEST-SEARCH gives each instruction to a worker (WORKER-MAP,
;;;; src/core/worker.lisp). Each plan, printed with its shared nodes
;;;; labelled, must be the same byte for byte as the plan of the search in
;;;; one process (*WORKERS* 1), which searches them one after the other. Each
;;;; instruction has memo tables of its own (GUEST-SEARCH): with one cover memo
;;;; for all of the same field widths, DFS and DFM had other plans of the same
;;;; cost after DFA, so the plans changed with the count of workers.

(in-package :isel)

(defparameter *names* (list 'isa.spu::a 'isa.spu::fsm 'isa.spu::shufb 'isa.spu::fa
                            'isa.spu::lqx 'isa.spu::stqd
                            'isa.spu::dfa 'isa.spu::dfs 'isa.spu::dfm))

(defun printed (tiling)
  (let ((*package* (find-package :keyword)) (*print-circle* t) (*print-pretty* nil))
    (prin1-to-string tiling)))

(let ((one (let ((*workers* 1)) (auto-pair-search 'isa.spu::spu :x86 :names *names*)))
      (many (auto-pair-search 'isa.spu::spu :x86 :names *names*)))
  (format t "workers: ~D~%" (worker-count))
  (dolist (name *names*)
    (let ((a (assoc name one)) (b (assoc name many)))
      (format t "~(~A~): ~A~%" name
              (cond ((null (cdr a)) "no plan")
                    ((string= (printed a) (printed b)) "the same")
                    (t "differs"))))))
