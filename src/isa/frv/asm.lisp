;;;; asm.lisp - compile-time FR-V VLIW assembler built from DEFFRV records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is a list of items:
;;;;   symbol                         label (byte address)
;;;;   integer                        raw 32-bit instruction word
;;;;   (vliw insn1 insn2 ...)         VLIW packet: P=0 on all slots except last (P=1)
;;;;   (mnemonic field-values...)     standalone instruction (P=1 automatically unless :p given)
;;;;                                  label operands on label16 / (labelh6 labell18) resolve PC-relative!

(in-package :isa.frv)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun frv-asm-find (mn)
    (or (find-if (lambda (i) (string-equal (symbol-name (insn-name i)) mn))
                 (isa-insn-list 'frv))
        (error "frv-assemble: unknown instruction ~A" mn)))

  (defun frv-asm-encode-one (form pack-bit pc labels)
    (let* ((mn (symbol-name (car form)))
           (args (cdr form))
           (insn (frv-asm-find mn))
           (flds (remove 'p (insn-fields insn) :key #'first))
           (kv (list :p pack-bit)))
      ;; Special handling for 24-bit label on frv-call (single label arg -> labelh6 + labell18)
      (cond
        ((and (eq (insn-name insn) 'frv-call) (= (length args) 1))
         (let* ((tgt (first args))
                (disp (if (symbolp tgt)
                          (ash (- (or (cdr (assoc tgt labels)) (error "frv-assemble: no label ~S" tgt)) pc) -2)
                          tgt))
                (u24 (ldb (byte 24 0) disp)))
           (setq kv (list* :labelh6 (ldb (byte 6 18) u24) :labell18 (ldb (byte 18 0) u24) kv))))
        (t
         (unless (= (length flds) (length args))
           (error "frv-assemble: ~A expects ~D args (~S), got ~D"
                  mn (length flds) (mapcar #'first flds) (length args)))
         (loop for f in flds for v in args
               do (let* ((fn (first f))
                         (w (third f))
                         (val (if (and (eq fn 'label16) (symbolp v))
                                  (ash (- (or (cdr (assoc v labels)) (error "frv-assemble: no label ~S" v)) pc) -2)
                                  v)))
                    (setq kv (list* (intern (symbol-name fn) :keyword) (ldb (byte w 0) val) kv))))))
      (apply #'isa-encode 'frv (insn-name insn) kv)))

  (defun frv-assemble (program origin)
    "Assemble PROGRAM placed at byte address ORIGIN; -> list of 32-bit big-endian words."
    (let ((labels nil) (pc origin) (words nil))
      (dolist (x program)
        (cond ((and x (symbolp x)) (push (cons x pc) labels))
              ((integerp x) (incf pc 4))
              ((and (consp x) (string-equal (symbol-name (car x)) "vliw"))
               (incf pc (* 4 (length (cdr x)))))
              (t (incf pc 4))))
      (setq pc origin)
      (dolist (x program (nreverse words))
        (cond ((and x (symbolp x)))
              ((integerp x) (push (ldb (byte 32 0) x) words) (incf pc 4))
              ((and (consp x) (string-equal (symbol-name (car x)) "vliw"))
               (let* ((slots (cdr x)) (n (length slots)))
                 (loop for s in slots for idx from 0
                       do (push (frv-asm-encode-one s (if (= idx (1- n)) 1 0) pc labels) words)
                          (incf pc 4))))
              (t (push (frv-asm-encode-one x 1 pc labels) words)
                 (incf pc 4))))))

  (defun frv-load-program (program origin)
    "Assemble PROGRAM into guest memory at byte address ORIGIN; -> byte address after it."
    (let ((at origin))
      (with-isa (frv)
        (dolist (w (frv-assemble program origin) at)
          (set-mem 32 at w)
          (setq at (+ at 4)))))))
