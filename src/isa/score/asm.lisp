;;;; asm.lisp - compile-time Sunplus S+core assembler (16/32/PCE on Score7, 16/32/48 on Score3).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Program items:
;;;;   symbol              label (2-byte aligned byte address)
;;;;   (pce form1 form2)   Score7 16+16 parallel execution pair (4 bytes, 4-byte aligned)
;;;;   (mnemonic args...)  16-bit, 32-bit or 48-bit instruction (matched in active model)

(in-package :isa.score)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun score-find-in-model (mn)
    "-> (list isa insn width) or NIL"
    (let ((s (symbol-name mn)))
      (dolist (spec '((score16 16) (score32 32) (score48 48)))
        (let* ((isa (first spec))
               (w (second spec))
               (i (find-if (lambda (x) (string-equal (symbol-name (insn-name x)) s))
                           (isa-insn-list isa))))
          (when i (return (list isa i w)))))))

  (defun score-item-size (item)
    (cond
      ((and item (symbolp item)) 0)
      ((and (consp item) (string-equal (symbol-name (car item)) "pce")) 4)
      ((consp item)
       (let ((hit (score-find-in-model (car item))))
         (unless hit (error "score-assemble: unknown instruction ~S" (car item)))
         (ash (third hit) -3)))
      (t (error "score-assemble: bad item ~S" item))))

  (defun score-encode-form (isa insn args pc labels)
    (let ((flds (insn-fields insn))
          (kv nil))
      (cond
        ((and args (keywordp (first args))) (setq kv args))
        ;; 32-bit PC-relative branch (disp1:10, disp0:9) -> 20-bit signed byte offset
        ((and (= (length args) 1) (find 'disp1 flds :key #'first) (not (find 'disp2 flds :key #'first)))
         (let* ((tgt (first args))
                (off (if (symbolp tgt)
                         (- (or (cdr (assoc tgt labels)) (error "score-assemble: no label ~S" tgt)) pc)
                         tgt))
                (u20 (ldb (byte 20 0) off)))
           (setq kv (list :disp1 (ldb (byte 10 10) u20) :disp0 (ldb (byte 9 1) u20)))))
        ;; 32-bit j/jl (disp24:24)
        ((and (= (length args) 1) (find 'disp24 flds :key #'first))
         (let* ((tgt (first args))
                (addr (if (symbolp tgt)
                          (or (cdr (assoc tgt labels)) (error "score-assemble: no label ~S" tgt))
                          tgt)))
           (setq kv (list :disp24 (ldb (byte 24 1) addr)))))
        ;; 16-bit j!/jl! (disp11:11)
        ((and (= (length args) 1) (find 'disp11 flds :key #'first))
         (let* ((tgt (first args))
                (addr (if (symbolp tgt)
                          (or (cdr (assoc tgt labels)) (error "score-assemble: no label ~S" tgt))
                          tgt)))
           (setq kv (list :disp11 (ldb (byte 11 1) addr)))))
        ;; 16-bit Score7 branch (disp8:8) -> 9-bit signed byte offset
        ((and (= (length args) 1) (find 'disp8 flds :key #'first))
         (let* ((tgt (first args))
                (off (if (symbolp tgt)
                         (- (or (cdr (assoc tgt labels)) (error "score-assemble: no label ~S" tgt)) pc)
                         tgt)))
           (setq kv (list :disp8 (ldb (byte 8 1) off)))))
        ;; 16-bit Score3 branch (disp9:9) -> 10-bit signed byte offset
        ((and (= (length args) 1) (find 'disp9 flds :key #'first))
         (let* ((tgt (first args))
                (off (if (symbolp tgt)
                         (- (or (cdr (assoc tgt labels)) (error "score-assemble: no label ~S" tgt)) pc)
                         tgt)))
           (setq kv (list :disp9 (ldb (byte 9 1) off)))))
        ;; Score3 bcmpeq/bcmpne: (ra rb target)
        ((and (= (length args) 3) (find 'disp2 flds :key #'first) (find 'rb flds :key #'first))
         (let* ((ra (first args)) (rb (second args)) (tgt (third args))
                (off (if (symbolp tgt)
                         (- (or (cdr (assoc tgt labels)) (error "score-assemble: no label ~S" tgt)) pc)
                         tgt))
                (u10 (ldb (byte 10 0) off)))
           (setq kv (list :ra ra :rb rb
                          :disp2 (ldb (byte 5 5) u10) :disp1 (ldb (byte 3 2) u10) :disp0 (ldb (byte 1 1) u10)))))
        ;; Score3 mbitclr/mbitset: (ra disp imm5)
        ((and (= (length args) 3) (find 'disp2 flds :key #'first) (find 'imm5 flds :key #'first))
         (let* ((ra (first args)) (disp (second args)) (imm5 (third args)))
           (setq kv (list :ra ra :imm5 imm5
                          :disp2 (ldb (byte 5 6) disp) :disp1 (ldb (byte 3 3) disp) :disp0 (ldb (byte 1 2) disp)))))
        ;; Score7 16-bit pop!/push!: (reg base) -> rd:4 hi:1 ra:3
        ((and (= (length args) 2) (find 'hi flds :key #'first))
         (let ((reg (first args)) (base (second args)))
           (setq kv (list :rd (ldb (byte 4 0) reg) :hi (ldb (byte 1 4) reg) :ra (ldb (byte 3 0) base)))))
        ;; Positional matching fields in encoding order
        (t
         (unless (= (length flds) (length args))
           (error "score-assemble: ~A expects ~D args (~S), got ~D"
                  (insn-name insn) (length flds) (mapcar #'first flds) (length args)))
         (loop for f in flds for v in args
               do (setq kv (list* (intern (symbol-name (first f)) :keyword)
                                  (ldb (byte (third f) 0) v) kv)))))
      (apply #'isa-encode isa (insn-name insn) kv)))

  (defun score-assemble (program origin)
    "Assemble PROGRAM at ORIGIN -> list of 16-bit little-endian halfwords with P-bits inserted."
    (let ((labels nil) (pc origin) (out nil)
          (is-s3 (not (null (isa-insn-list 'score48)))))
      (dolist (item program)
        (if (and item (symbolp item))
            (push (cons item pc) labels)
            (incf pc (score-item-size item))))
      (setq pc origin)
      (dolist (item program (nreverse out))
        (cond
          ((and item (symbolp item)))
          ((string-equal (symbol-name (car item)) "pce")
           (let* ((f1 (second item))
                  (f2 (third item))
                  (h1 (score-find-in-model (car f1)))
                  (h2 (score-find-in-model (car f2)))
                  (w1 (score-encode-form 'score16 (second h1) (cdr f1) pc labels))
                  (w2 (score-encode-form 'score16 (second h2) (cdr f2) pc labels)))
             ;; LE 32-bit word: lo halfword = w2|0x8000, hi halfword = w1&0x7FFF
             (push (logior (logand w2 #x7FFF) #x8000) out)
             (push (logand w1 #x7FFF) out)
             (incf pc 4)))
          (t
           (let* ((hit (score-find-in-model (car item)))
                  (isa (first hit)) (insn (second hit)) (w (third hit))
                  (val (score-encode-form isa insn (cdr item) pc labels)))
             (ecase w
               (16 (push (logand val #x7FFF) out))
               (32 (if is-s3
                       (progn
                         (push (logior (ldb (byte 15 15) val) #x8000) out)
                         (push (ldb (byte 15 0) val) out))
                       (progn
                         ;; Score7 LE 32-bit: lo halfword first (bit 15=1), hi halfword second (bit 15=1)
                         (push (logior (ldb (byte 15 0) val) #x8000) out)
                         (push (logior (ldb (byte 15 15) val) #x8000) out))))
               (48 (push (logior (ldb (byte 15 30) val) #x8000) out)
                   (push (logior (ldb (byte 15 15) val) #x8000) out)
                   (push (ldb (byte 15 0) val) out)))
             (incf pc (ash w -3))))))))

  (defun score-load-program (program origin)
    (let ((at origin))
      (with-isa (score32)
        (dolist (hw (score-assemble program origin) at)
          (set-mem 16 at hw)
          (setq at (+ at 2)))))))
