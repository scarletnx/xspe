;;;; asm.lisp - compile-time Zilog eZ80 assembler driven by gen/opcodes.lisp tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is a list of symbols (labels), raw byte integers, or instruction forms:
;;;;   (mnem op1 op2 ...)
;;;;   (:sis mnem ...) / (:lis mnem ...) / (:sil mnem ...) / (:lil mnem ...)
;;;; Operands use the same normalized notation as gen/opcodes.lisp, with concrete
;;;; values for immediates/displacements/labels:
;;;;   - registers: b c d e h l a ixh ixl iyh iyl bc de hl sp af af2 ix iy i r mb
;;;;   - memory: (hl) (bc) (de) (sp) (ix) (iy) (ix d) (iy d) (addr) (port)
;;;;   - lea/pea: (ix+ d) (iy+ d)
;;;;   - conditions: nz z nc c po pe p m
;;;;   - immediate or label: integer or label symbol

(in-package :isa.ez80)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun ez80-asm-match-op (spec arg)
    "Return T if assembly argument ARG matches table operand SPEC."
    (let ((sn (ez-opn spec)))
      (cond
        ((integerp (car spec)) (and (integerp arg) (= arg (car spec))))
        ((and (ez-disp-p spec) (ez-mem-p spec))
         (and (consp arg) (= (length arg) 2) (symbolp (car arg))
              (string-equal (symbol-name (car arg)) sn) (integerp (second arg))))
        ((ez-disp-p spec)
         (and (consp arg) (= (length arg) 2) (symbolp (car arg))
              (string-equal (symbol-name (car arg)) (concatenate 'string sn "+"))
              (integerp (second arg))))
        ((ez-mem-p spec)
         (cond
           ((member sn '("nn" "n") :test #'string=)
            (and (consp arg) (= (length arg) 1)
                 (or (integerp (car arg))
                     (and (symbolp (car arg))
                          (not (member (string-downcase (symbol-name (car arg)))
                                       '("hl" "bc" "de" "sp" "ix" "iy" "c") :test #'string=))))))
           (t (and (consp arg) (= (length arg) 1) (symbolp (car arg))
                   (string-equal (symbol-name (car arg)) sn)))))
        ((member sn '("n" "e8" "nn") :test #'string=)
         (or (integerp arg)
             (and (symbolp arg)
                  (not (member (string-downcase (symbol-name arg))
                               '("a" "b" "c" "d" "e" "h" "l" "ixh" "ixl" "iyh" "iyl"
                                 "bc" "de" "hl" "sp" "af" "af2" "ix" "iy" "i" "r" "mb"
                                 "nz" "z" "nc" "po" "pe" "p" "m")
                               :test #'string=)))))
        (t (and (symbolp arg) (string-equal (symbol-name arg) sn))))))

  (defun ez80-asm-lookup (mnem args)
    "Find (prefix-byte-or-nil opcode table-ops) matching MNEM and ARGS across all 5 tables."
    (let ((mname (string-downcase (symbol-name mnem))))
      (dolist (tbl (list (list nil (ez80-main-entries))
                         (list #xCB (ez80-cb-entries))
                         (list #xED (ez80-ed-entries))
                         (list #xDD (ez80-dd-entries))
                         (list #xFD (ez80-fd-entries))))
        (dolist (e (second tbl))
          (when (and (string= (string-downcase (symbol-name (second e))) mname)
                     (= (length (third e)) (length args))
                     (every #'ez80-asm-match-op (third e) args))
            (return-from ez80-asm-lookup (list (first tbl) (first e) (third e))))))
      (error "ez80-assemble: no matching opcode for (~A ~{~S~^ ~})" mnem args)))

  (defun ez80-asm-encode-one (form pc labels adl)
    (let ((sfx nil) (rest form) (il adl) (bytes nil))
      (when (member (car rest) '(:sis :lis :sil :lil))
        (setq sfx (ecase (car rest) (:sis #x40) (:lis #x49) (:sil #x52) (:lil #x5B))
              il (if (member (car rest) '(:sil :lil)) 1 0)
              rest (cdr rest)))
      (when sfx (push sfx bytes))
      (destructuring-bind (pref op specs) (ez80-asm-lookup (car rest) (cdr rest))
        (when pref (push pref bytes))
        (push op bytes)
        (let ((imm-size (+ (length bytes)
                           (loop for s in specs sum
                                 (let ((sn (ez-opn s)))
                                   (cond ((ez-disp-p s) 1)
                                         ((string= sn "nn") (if (= il 1) 3 2))
                                         ((member sn '("n" "e8") :test #'string=) 1)
                                         (t 0)))))))
          (loop for s in specs for a in (cdr rest) do
            (let ((sn (ez-opn s)))
              (cond
                ((ez-disp-p s)
                 (push (ldb (byte 8 0) (second a)) bytes))
                ((string= sn "n")
                 (let ((v (if (consp a) (car a) a)))
                   (push (ldb (byte 8 0) v) bytes)))
                ((string= sn "e8")
                 (let ((off (if (symbolp a)
                                (if labels
                                    (- (or (cdr (assoc a labels))
                                           (error "ez80-assemble: unknown label ~S" a))
                                       (+ pc imm-size))
                                    0)
                                a)))
                   (push (ldb (byte 8 0) off) bytes)))
                ((string= sn "nn")
                 (let* ((raw (if (consp a) (car a) a))
                        (val (if (symbolp raw)
                                 (if labels
                                     (or (cdr (assoc raw labels))
                                         (error "ez80-assemble: unknown label ~S" raw))
                                     0)
                                 raw)))
                   (push (ldb (byte 8 0) val) bytes)
                   (push (ldb (byte 8 8) val) bytes)
                   (when (= il 1) (push (ldb (byte 8 16) val) bytes)))))))))
      (nreverse bytes)))

  (defun ez80-assemble (program origin &key (adl (with-isa (ez80) (feature-case (:z80-reset 0) (t 1)))))
    "Assemble PROGRAM at byte address ORIGIN (default ADL from active model); -> list of bytes."
    (let ((labels nil) (pc origin) (out nil))
      (dolist (x program)
        (cond ((and x (symbolp x)) (push (cons x pc) labels))
              ((integerp x) (incf pc 1))
              (t (incf pc (length (ez80-asm-encode-one x pc nil adl))))))
      (setq pc origin)
      (dolist (x program (nreverse out))
        (cond ((and x (symbolp x)))
              ((integerp x) (push (ldb (byte 8 0) x) out) (incf pc 1))
              (t (let ((bs (ez80-asm-encode-one x pc labels adl)))
                   (dolist (b bs) (push b out))
                   (incf pc (length bs))))))))

  (defun ez80-load-program (program origin &key (adl (with-isa (ez80) (feature-case (:z80-reset 0) (t 1)))))
    "Assemble PROGRAM at ORIGIN into guest memory; -> address after it."
    (let ((at origin))
      (dolist (b (ez80-assemble program origin :adl adl) at)
        (mem-write 8 at b :le)
        (setq at (+ at 1))))))
