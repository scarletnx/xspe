;;;; exec.lisp - per-model BPF decoders and bounded slot execution.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)

(defmacro define-bpf-execution (isa)
  (let ((illegal (bpf-id isa 'illegal)) (execute (bpf-id isa 'execute))
        (pc (bpf-id isa 'pc)) (npc (bpf-id isa 'npc))
        (exc (bpf-id isa 'exc)) (size (bpf-id isa 'size)))
    `(progn
       (defun ,illegal (cpu word)
         (declare (type ,isa cpu) (type u64 word) (ignore word))
         (with-isa (,isa) (raise :illegal)))
       (define-decoder ,(bpf-id isa 'decode) ,isa)
       (define-executor ,execute ,isa :illegal ,illegal)
       (defun ,(bpf-id isa 'step) (cpu)
         (declare (type ,isa cpu))
         (with-isa (,isa)
           (let ((p (,pc cpu)))
             (if (or (>= p (,size cpu)) (>= p 8192)) (raise :bounds)
                 (progn
                   (setf (,npc cpu) (wrap 32 (1+ p)))
                   (,execute cpu (aref (,(bpf-id isa 'code) cpu) p))
                   (when (= 0 (,exc cpu)) (setf (,pc cpu) (,npc cpu))))))))
       (defun ,(bpf-id isa 'run) (cpu budget)
         (declare (type ,isa cpu) (type u32 budget))
         (let ((count 0))
           (declare (type u32 count))
           (loop while (and (= (,exc cpu) 0) (< count budget)) do
             (,(bpf-id isa 'step) cpu)
             (setq count (wrap 32 (1+ count))))
           count)))))

(define-bpf-execution ebpf)
(define-bpf-execution cbpf)
