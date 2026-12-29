;;;; exec.lisp - per-model C-SKY executors, decoders, fetch, step and run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Instruction fetch:
;;;;   ABIv1 (ck610): fetches a 16-bit halfword h0 at PC.
;;;;   ABIv2 (ck801..ck860): fetches h0 at PC; if bits 15..14 of h0 are 11
;;;;     ((h0 & #xC000) == #xC000), fetches h1 at PC+2 and forms the 32-bit
;;;;     word (h0 << 16) | h1; otherwise forms (h0 << 16) so 16-bit patterns
;;;;     in bits 31..16 decode directly alongside 32-bit patterns.
;;;;
;;;; Any encoding in gen/opcodes.lisp without explicit semantics is registered as
;;;; refusing with +refused-undescribed+ (stop = 3).

(in-package :isa.csky)

(defmacro define-csky-cpu (m)
  (let* ((isa (csky-model-isa m))
         (is-v1 (eq m :ck610))
         (word-type (if is-v1 '(unsigned-byte 16) '(unsigned-byte 32)))
         (missing (let ((have (mapcar #'insn-name (isa-insn-list isa))))
                    (remove-if (lambda (e) (member (first e) have)) (csky-encodings m))))
         (execute (csky-sym m 'execute))
         (decode  (csky-sym m 'decode))
         (illegal (csky-sym m 'illegal))
         (step    (csky-sym m 'step))
         (run     (csky-sym m 'run)))
    `(progn
       ,@(mapcar (lambda (e)
                   `(definsn ,isa ,(first e) ,(second e) (:doc "not described yet: refused")
                      (block csky-sem (refuse +refused-undescribed+) 0)))
                 missing)
       (defun ,illegal (cpu insn)
         (declare (type csky-cpu cpu) (type ,word-type insn) (ignorable insn))
         (with-isa (,isa)
           (block csky-sem (raise :illegal) 0)))
       (define-executor ,execute ,isa :illegal ,illegal)
       (define-decoder ,decode ,isa)
       (defun ,step (cpu)
         (declare (type csky-cpu cpu))
         (with-isa (,isa)
           (block csky-sem
             (cond
               ((>= (csky-stop cpu) 2) 0)
               ((and (/= (csky-irq cpu) 0) (/= (logand (reg cr +cr-psr+) #x40) 0))
                (setf (csky-irq cpu) 0 (csky-stop cpu) 0)
                (mcall take-exception +exc-irq+)
                0)
               ((= (csky-stop cpu) 1) 0)
               (t
                (let ((pc (csky-pc cpu)))
                  (if (/= (logand pc 1) 0)
                      (setf (csky-exc cpu) +exc-misaligned+)
                      (let* ((h0 (csky-mem-r16 cpu pc))
                             (word ,(if is-v1
                                        'h0
                                        '(if (= (logand h0 #xC000) #xC000)
                                             (logior (ash (the (unsigned-byte 32) h0) 16)
                                                     (csky-mem-r16 cpu (wrap 32 (+ pc 2))))
                                             (ash (the (unsigned-byte 32) h0) 16)))))
                        ;; SCE: the next instruction's bit is used up, and a 0 skips it. A fault gives the bit
                        ;; back, since the instruction runs again; a trap does not
                        (let ((bits (csky-sce cpu)))
                          (when (> bits 1) (setf (csky-sce cpu) (ash bits -1)))
                          (if (and (> bits 1) (= (logand bits 1) 0))
                              (setf (csky-npc cpu)
                                    (wrap 32 (+ pc ,(if is-v1 2 '(if (= (logand h0 #xC000) #xC000) 4 2)))))
                              (,execute cpu word))
                          (let ((code (csky-exc cpu)))
                            (when (and (> bits 1) (/= code 0)
                                       (not (and (>= code +exc-trap0+) (<= code +exc-trap3+))))
                              (setf (csky-sce cpu) bits)))))))
                (let ((code (csky-exc cpu)))
                  (cond
                    ((= code 0) (setf (csky-pc cpu) (csky-npc cpu)))
                    ((= code +exc-refused+) (setf (csky-stop cpu) 3))
                    (t (setf (csky-exc cpu) 0)
                       (mcall take-exception code))))
                0)))))
       (defun ,run (cpu n)
         "Run up to N instructions, stopping early on halt or refusal; returns steps executed."
         (declare (type csky-cpu cpu) (type (unsigned-byte 32) n))
         (let ((k 0))
           (declare (type (unsigned-byte 32) k))
           (loop while (and (< k n) (= (csky-stop cpu) 0)) do
             (,step cpu)
             (setq k (+ k 1)))
           k)))))

(defmacro define-csky-cpus ()
  `(progn ,@(mapcar (lambda (m) `(define-csky-cpu ,m)) (csky-models))))
(define-csky-cpus)
