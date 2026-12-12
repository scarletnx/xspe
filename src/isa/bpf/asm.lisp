;;;; asm.lisp - BPF assembly and disassembly in 64-bit slots [RFC9669] [PCAP105].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bpf)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bpf-assemble (isa name &rest args)
    "Return the list of slots for NAME. A wide load takes :imm and optionally :high."
    (let* ((ins (find-insn isa name)) (wide (eq (insn-name ins) 'lddw))
           (fields (insn-fields ins)))
      (loop for (key value) on args by #'cddr do
        (let* ((field (find (symbol-name key) fields :key (lambda (f) (symbol-name (car f))) :test #'equal))
               (w (cond ((and wide (eq key :high)) 32)
                        ((and wide (eq key :imm) (null (getf args :high))) 64)
                        (field (third field))
                        (t (error "unknown BPF field ~A on ~A" key name)))))
          (unless (and (integerp value) (<= (- (ash 1 (1- w))) value) (< value (ash 1 w)))
            (error "BPF field ~S cannot hold ~S" key value))))
      (let ((word (apply #'isa-encode isa name args)))
        (if wide
            (list word (ash (wrap 32 (getf args :high (ash (getf args :imm 0) -32))) 32))
            (list word)))))

  (defun bpf-disassemble (isa words &optional (pos 0))
    "Return an assembly form and the position after it. Preserve both halves of wide loads."
    (let* ((word (aref words pos))
           (index (ecase isa (ebpf (ebpf-decode word)) (cbpf (cbpf-decode word)))))
      (when (< index 0) (error "reserved BPF instruction ~X" word))
      (let* ((ins (nth index (isa-insn-list isa))) (name (insn-name ins))
             (wide (eq name 'lddw))
             (args (loop for (field p w) in (insn-fields ins)
                         append (list (intern (symbol-name field) :keyword) (ldb (byte w p) word)))))
        (when wide
          (when (or (>= (1+ pos) (length words)) (/= 0 (wrap 32 (aref words (1+ pos)))))
            (error "invalid wide continuation"))
          (setq args (append args (list :high (ash (aref words (1+ pos)) -32)))))
        (values (cons name args) (+ pos (if wide 2 1)))))))
