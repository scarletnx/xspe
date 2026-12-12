;;;; asm.lisp - compile-time Blackfin assembler built from the DEFBFIN16/DEFBFIN32 records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is a list of items:
;;;;   symbol                         label (byte address)
;;;;   integer                        raw 16-bit halfword
;;;;   (format field-values...)       canonical 16-bit or 32-bit format from gen/opcodes.lisp
;;;;   (parallel dsp32 slot1 slot2)   64-bit multi-issue packet (sets M=1 on dsp32)
;;;;   convenience aliases:
;;;;     (nop), (rts), (link n), (unlink),
;;;;     (jump.s target), (jump.l target), (call target),
;;;;     (if-cc-jump target), (if-ncc-jump target),
;;;;     (lsetup start-lbl end-lbl c preg),
;;;;     (r=imm dst imm16), (r.l=imm dst u16), (r.h=imm dst u16), (p=imm dst imm16),
;;;;     (add32 dst src0 src1), (sub32 dst src0 src1), (mul32 dst src),
;;;;     (mov-dd dst src), (mov-pp dst src), (cc=eq a b), (cc=lt a b)

(in-package :isa.bfin)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun bfin-asm-find-insn (mnemonic)
    (let ((i16 (find-if (lambda (x) (and (insn-asm x) (string-equal (car (insn-asm x)) mnemonic)))
                        (isa-insn-list 'bfin16))))
      (if i16
          (list 'bfin16 i16 2)
          (let ((i32 (find-if (lambda (x) (and (insn-asm x) (string-equal (car (insn-asm x)) mnemonic)))
                              (isa-insn-list 'bfin32))))
            (if i32
                (list 'bfin32 i32 4)
                (error "bfin-assemble: unknown instruction ~A" mnemonic))))))

  (defun bfin-asm-item-bytes (x)
    (cond
      ((and x (symbolp x)) 0)
      ((integerp x) 2)
      ((not (consp x)) (error "bfin-assemble: bad item ~S" x))
      (t (let ((mn (string-downcase (symbol-name (car x)))))
           (cond
             ((string= mn "parallel") 8)
             ((member mn '("nop" "rts" "jump.s" "if-cc-jump" "if-ncc-jump"
                           "add32" "sub32" "mul32" "mov-dd" "mov-pp" "cc=eq" "cc=lt")
                      :test #'string=)
              2)
             ((member mn '("link" "unlink" "jump.l" "call" "lsetup"
                           "r=imm" "r.l=imm" "r.h=imm" "p=imm")
                      :test #'string=)
              4)
             (t (third (bfin-asm-find-insn mn))))))))

  (defun bfin-resolve-off (target pc labels bits &key unsigned)
    (let ((diff (if (symbolp target)
                    (let ((dst (or (cdr (assoc target labels))
                                   (error "bfin-assemble: unknown label ~S" target))))
                      (ash (- dst pc) -1))
                    target)))
      (if unsigned
          (progn
            (unless (<= 0 diff (1- (ash 1 bits)))
              (error "bfin-assemble: unsigned offset ~D does not fit ~D bits" diff bits))
            diff)
          (progn
            (unless (<= (- (ash 1 (1- bits))) diff (1- (ash 1 (1- bits))))
              (error "bfin-assemble: signed offset ~D does not fit ~D bits" diff bits))
            (ldb (byte bits 0) diff)))))

  (defun bfin-encode-canonical (mn operands)
    (let* ((found (bfin-asm-find-insn mn))
           (isa (first found))
           (insn (second found))
           (bytes (third found))
           (spec (cdr (insn-asm insn)))
           (fields nil))
      (unless (= (length spec) (length operands))
        (error "bfin-assemble: ~A expects ~D operands, got ~D" mn (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (let ((w (third (find s (insn-fields insn) :key #'first))))
                 (setq fields (list* (intern (symbol-name s) :keyword)
                                     (ldb (byte w 0) v) fields))))
      (let ((word (apply #'isa-encode isa (insn-name insn) fields)))
        (if (= bytes 2)
            (list (ldb (byte 16 0) word))
            (list (ldb (byte 16 16) word) (ldb (byte 16 0) word))))))

  (defun bfin-encode-item (x pc labels)
    (let ((mn (string-downcase (symbol-name (car x))))
          (a (cdr x)))
      (cond
        ((string= mn "parallel")
         (let* ((w0 (bfin-encode-item (first a) pc labels))
                (w1 (bfin-encode-item (second a) (+ pc 4) labels))
                (w2 (bfin-encode-item (third a) (+ pc 6) labels)))
           (unless (and (= (length w0) 2) (= (length w1) 1) (= (length w2) 1))
             (error "bfin-assemble: parallel requires (dsp32 slot16 slot16)"))
           (list (logior (first w0) #x0800) (second w0) (first w1) (first w2))))
        ((string= mn "nop") (bfin-encode-canonical "progctrl" '(0 0)))
        ((string= mn "rts") (bfin-encode-canonical "progctrl" '(1 0)))
        ((string= mn "link") (bfin-encode-canonical "linkage" (list 0 (ash (first a) -2))))
        ((string= mn "unlink") (bfin-encode-canonical "linkage" '(1 0)))
        ((string= mn "jump.s")
         (bfin-encode-canonical "ujump" (list (bfin-resolve-off (first a) pc labels 12))))
        ((string= mn "if-cc-jump")
         (bfin-encode-canonical "brcc" (list 1 0 (bfin-resolve-off (first a) pc labels 10))))
        ((string= mn "if-ncc-jump")
         (bfin-encode-canonical "brcc" (list 0 0 (bfin-resolve-off (first a) pc labels 10))))
        ((string= mn "jump.l")
         (bfin-encode-canonical "calla" (list 0 (bfin-resolve-off (first a) pc labels 24))))
        ((string= mn "call")
         (bfin-encode-canonical "calla" (list 1 (bfin-resolve-off (first a) pc labels 24))))
        ((string= mn "lsetup")
         ;; (lsetup start-lbl end-lbl c preg) -> rop=1
         (let ((soff (bfin-resolve-off (first a) pc labels 4 :unsigned t))
               (eoff (bfin-resolve-off (second a) pc labels 10 :unsigned t)))
           (bfin-encode-canonical "loopsetup" (list 1 (third a) soff (fourth a) eoff))))
        ((string= mn "r=imm") (bfin-encode-canonical "ldimmhalf" (list 0 0 1 0 (first a) (second a))))
        ((string= mn "r.l=imm") (bfin-encode-canonical "ldimmhalf" (list 0 0 0 0 (first a) (second a))))
        ((string= mn "r.h=imm") (bfin-encode-canonical "ldimmhalf" (list 0 1 0 0 (first a) (second a))))
        ((string= mn "p=imm") (bfin-encode-canonical "ldimmhalf" (list 0 0 1 1 (first a) (second a))))
        ((string= mn "add32") (bfin-encode-canonical "comp3op" (list 0 (first a) (third a) (second a))))
        ((string= mn "sub32") (bfin-encode-canonical "comp3op" (list 1 (first a) (third a) (second a))))
        ((string= mn "mul32") (bfin-encode-canonical "alu2op" (list 3 (second a) (first a))))
        ((string= mn "mov-dd") (bfin-encode-canonical "regmv" (list 0 0 (first a) (second a))))
        ((string= mn "mov-pp") (bfin-encode-canonical "regmv" (list 1 1 (first a) (second a))))
        ((string= mn "cc=eq") (bfin-encode-canonical "ccflag" (list 0 0 0 (second a) (first a))))
        ((string= mn "cc=lt") (bfin-encode-canonical "ccflag" (list 0 1 0 (second a) (first a))))
        (t (bfin-encode-canonical mn a)))))

  (defun bfin-assemble (program origin)
    "Assemble PROGRAM placed at byte address ORIGIN; -> list of 16-bit halfwords."
    (let ((labels nil) (pc origin) (words nil))
      (dolist (x program)
        (if (and x (symbolp x))
            (push (cons x pc) labels)
            (incf pc (bfin-asm-item-bytes x))))
      (setq pc origin)
      (dolist (x program (nreverse words))
        (cond
          ((and x (symbolp x)))
          ((integerp x) (push (ldb (byte 16 0) x) words) (incf pc 2))
          (t (let ((ws (bfin-encode-item x pc labels)))
               (dolist (w ws) (push w words))
               (incf pc (* 2 (length ws)))))))))

  (defun bfin-load-program (program origin)
    "Assemble PROGRAM into guest memory at byte address ORIGIN; -> byte address after it."
    (let ((at origin))
      (with-isa (bfin16)
        (dolist (w (bfin-assemble program origin) at)
          (set-mem 16 at w)
          (setq at (+ at 2)))))))
