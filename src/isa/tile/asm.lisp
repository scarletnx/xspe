;;;; asm.lisp - compile-time Tilera VLIW bundle assembler built from active model records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is a list of items:
;;;;   symbol                         label (byte address, 8-byte aligned)
;;;;   integer                        raw 64-bit bundle
;;;;   (x slot0 slot1)                X-mode 2-slot parallel bundle
;;;;   (y slot0 slot1 slot2)          Y-mode 3-slot parallel bundle
;;;;   (mnemonic args...)             single-instruction X-mode bundle (paired with nop)
;;;;
;;;; Each slot is (mnemonic field-values...) or (mnemonic :key val ...); label targets
;;;; on branch/jump instructions resolve PC-relative in 8-byte bundle units!

(in-package :isa.tile)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun tile-asm-slot (isa form pc labels)
    (let* ((mn (symbol-name (car form)))
           (args (cdr form))
           (insn (or (find-if (lambda (i) (string-equal (symbol-name (insn-name i)) mn))
                              (isa-insn-list isa))
                     (error "tile-assemble: ~A not found on pipe ~S" mn isa)))
           (flds (remove-if (lambda (f) (member (first f) '(_ sn))) (insn-fields insn)))
           (kv nil))
      (cond
        ;; Keyword form (:rd 1 :ra 2 ...)
        ((and args (keywordp (first args)))
         (setq kv args))
        ;; Branch with (ra label) -> broff1 + broff0
        ((and (= (length args) 2) (find 'broff1 flds :key #'first))
         (let* ((ra (first args))
                (tgt (second args))
                (off (if (symbolp tgt)
                         (ash (- (or (cdr (assoc tgt labels)) (error "tile-assemble: no label ~S" tgt)) pc) -3)
                         tgt))
                (u17 (ldb (byte 17 0) off))
                (w0 (third (find 'broff0 flds :key #'first))))
           (setq kv (list :ra ra :broff0 (ldb (byte w0 0) u17) :broff1 (ldb (byte (- 17 w0) w0) u17)))))
        ;; Jump/call with single label target (TILE-Gx jumpoff 27b)
        ((and (= (length args) 1) (find 'jumpoff flds :key #'first))
         (let* ((tgt (first args))
                (off (if (symbolp tgt)
                         (ash (- (or (cdr (assoc tgt labels)) (error "tile-assemble: no label ~S" tgt)) pc) -3)
                         tgt)))
           (setq kv (list :jumpoff (ldb (byte 27 0) off)))))
        ;; MTSPR with (spr ra)
        ((and (= (length args) 2) (find 'mtspr1 flds :key #'first))
         (let ((spr (first args)) (ra (second args)))
           (setq kv (list :ra ra :mtspr0 (ldb (byte 6 0) spr) :mtspr1 (ldb (byte 8 6) spr)))))
        ;; Store-add with (ra rb imm8) -> dimm81 + dimm80
        ((and (= (length args) 3) (find 'dimm81 flds :key #'first))
         (let ((ra (first args)) (rb (second args)) (imm (ldb (byte 8 0) (third args))))
           (setq kv (list :ra ra :rb rb :dimm80 (ldb (byte 6 0) imm) :dimm81 (ldb (byte 2 6) imm)))))
        ;; Positional matching fields in encoding order (rd ra rb -> actually in TILE encodings MSB-first is rb ra rd,
        ;; so map positional args in natural Tilera asm order: rd first (if present), then ra, then rb/imm/shamt/bfstart/bfend!)
        (t
         (let ((order (remove-if-not
                       (lambda (s) (find s flds :key #'first))
                       '(rd ra rb imm8 imm16 shamt bfstart bfend mmstart mmend mfspr))))
           (unless (= (length order) (length args))
             (error "tile-assemble: ~A expects ~D args (~S), got ~D" mn (length order) order (length args)))
           (loop for sym in order for v in args
                 do (let ((w (third (find sym flds :key #'first))))
                      (setq kv (list* (intern (symbol-name sym) :keyword) (ldb (byte w 0) v) kv)))))))
      (apply #'isa-encode isa (insn-name insn) kv)))

  (defun tile-assemble (program origin)
    "Assemble PROGRAM placed at 8-byte aligned ORIGIN; -> list of 64-bit little-endian bundles."
    (let ((labels nil) (pc origin) (out nil)
          (nop-form (if (find 'nop (isa-insn-list 'tile-x0) :key #'insn-name) '(nop) '(pro-nop))))
      (dolist (item program)
        (if (and item (symbolp item))
            (push (cons item pc) labels)
            (incf pc 8)))
      (setq pc origin)
      (dolist (item program (nreverse out))
        (cond
          ((and item (symbolp item)))
          ((integerp item) (push (ldb (byte 64 0) item) out) (incf pc 8))
          ((and (consp item) (string-equal (symbol-name (car item)) "x"))
           (let ((s0 (tile-asm-slot 'tile-x0 (second item) pc labels))
                 (s1 (tile-asm-slot 'tile-x1 (third item) pc labels)))
             (push (tile-pack-x s0 s1) out)
             (incf pc 8)))
          ((and (consp item) (string-equal (symbol-name (car item)) "y"))
           (let ((s0 (tile-asm-slot 'tile-y0 (second item) pc labels))
                 (s1 (tile-asm-slot 'tile-y1 (third item) pc labels))
                 (s2 (tile-asm-slot 'tile-y2 (fourth item) pc labels)))
             (push (tile-pack-y s0 s1 s2) out)
             (incf pc 8)))
          (t
           (let ((mn (symbol-name (car item))))
             (if (find-if (lambda (i) (string-equal (symbol-name (insn-name i)) mn)) (isa-insn-list 'tile-x0))
                 (push (tile-pack-x (tile-asm-slot 'tile-x0 item pc labels)
                                    (tile-asm-slot 'tile-x1 nop-form pc labels)) out)
                 (push (tile-pack-x (tile-asm-slot 'tile-x0 nop-form pc labels)
                                    (tile-asm-slot 'tile-x1 item pc labels)) out))
             (incf pc 8)))))))

  (defun tile-load-program (program origin)
    (let ((at origin))
      (with-isa (tile-x0)
        (dolist (b (tile-assemble program origin) at)
          (set-mem 64 at b)
          (setq at (+ at 8)))))))
