;;;; asm.lisp - compile-time Axis CRIS v10 / v32 assembler built from the DEFCRIS records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is a list of items placed from even byte address ORIGIN:
;;;;   symbol                label (byte address)
;;;;   (:u16 hw)             raw 16-bit halfword
;;;;   (:u32 word)           raw 32-bit dword (as two little-endian 16-bit halfwords)
;;;;   (mnemonic args...)    instruction (canonical or standard alias)
;;;;
;;;; Returns a list of 16-bit little-endian instruction halfwords.

(in-package :isa.cris)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *cris-cc-map*
    '(("cc" . 0) ("hs" . 0) ("cs" . 1) ("lo" . 1) ("ne" . 2) ("eq" . 3)
      ("vc" . 4) ("vs" . 5) ("pl" . 6) ("mi" . 7) ("ls" . 8) ("hi" . 9)
      ("ge" . 10) ("lt" . 11) ("gt" . 12) ("le" . 13) ("a" . 14)
      ("wf" . 15) ("sb" . 15)))

  (defparameter *cris-swap-map*
    '(("not" . 8) ("swapn" . 8) ("swapw" . 4) ("swapnw" . 12)
      ("swapb" . 2) ("swapnb" . 10) ("swapwb" . 6) ("swapnwb" . 14)
      ("swapr" . 1) ("swapnr" . 9) ("swapwr" . 5) ("swapnwr" . 13)
      ("swapbr" . 3) ("swapnbr" . 11) ("swapwbr" . 7) ("swapnwbr" . 15)))

  (defun cris-v32-model-p ()
    (model-has-all (isa-model 'cris) '(:crisv32)))

  (defun cris-check-uint (v bits what)
    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
      (error "cris-assemble: ~A ~S does not fit ~D unsigned bits" what v bits))
    v)

  (defun cris-check-sint (v bits what)
    (unless (and (integerp v) (<= (- (ash 1 (1- bits))) v (1- (ash 1 (1- bits)))))
      (error "cris-assemble: ~A ~S does not fit ~D signed bits" what v bits))
    (ldb (byte bits 0) v))

  (defun cris-expand-alias (form)
    "Expand CRIS mnemonic alias FORM into canonical (name args...)."
    (let* ((mn (string-downcase (symbol-name (car form))))
           (args (cdr form)))
      (cond
        ;; nop: v32 = setf 0,0 (#x05B0), v10 = addi 0,0,15 (#x050F)
        ((string= mn "nop")
         (if (cris-v32-model-p) '(setf 0 0) '(addi 0 0 15)))
        ((string= mn "ax") '(setf 1 0))
        ((string= mn "ei") '(setf 2 0))
        ((string= mn "di") '(clearf 2 0))
        ;; ret/rete/retn (v32) and ret/reti/retb (v10)
        ((string= mn "ret")
         (if (cris-v32-model-p) '(jump-p 11) '(move-pr 11 15)))
        ((string= mn "rete") '(jump-p 10))
        ((string= mn "retn") '(jump-p 12))
        ((string= mn "reti") '(move-pr 10 15))
        ((string= mn "retb") '(move-pr 14 15))
        ;; v32 call/branch shortcuts
        ((string= mn "bsr")  (list 'bas (first args) 11))
        ((string= mn "bsrc") (list 'basc (first args) 11))
        ((string= mn "ba-d") (list 'bas (first args) 0))
        ((string= mn "jsr-r") (if (cris-v32-model-p) (list 'jas-r (first args) 11) (list 'jump-r (first args) 11)))
        ((string= mn "jsr-c") (if (cris-v32-model-p) (list 'jas-c (first args) 11) (list 'jump-m 1 15 11)))
        ((string= mn "pop") (list 'move-m 2 1 14 (first args)))
        ;; swap* / not
        ((assoc mn *cris-swap-map* :test #'string=)
         (list 'swap (cdr (assoc mn *cris-swap-map* :test #'string=)) (first args)))
        ;; b<cc> (short 9-bit)
        ((and (>= (length mn) 2) (char= (char mn 0) #\b)
              (assoc (subseq mn 1) *cris-cc-map* :test #'string=))
         (list 'bcc (cdr (assoc (subseq mn 1) *cris-cc-map* :test #'string=)) (first args)))
        ;; s<cc>
        ((and (>= (length mn) 2) (char= (char mn 0) #\s)
              (assoc (subseq mn 1) *cris-cc-map* :test #'string=))
         (list 'scc (cdr (assoc (subseq mn 1) *cris-cc-map* :test #'string=)) (first args)))
        (t form))))

  (defun cris-asm-insn (mnemonic)
    (or (find-if (lambda (i) (string-equal (symbol-name (insn-name i)) mnemonic))
                 (isa-insn-list 'cris))
        (error "cris-assemble: no instruction ~A in active model" mnemonic)))

  (defun cris-extra-words (insn)
    "Number of extra 16-bit words encoded directly by INSN's :asm spec (0, 1 or 2)."
    (let ((spec (cdr (insn-asm insn))))
      (cond ((find-if (lambda (s) (and (consp s) (eq (car s) 'rel16))) spec) 1)
            ((find-if (lambda (s) (and (consp s) (member (car s) '(rel32 abs32)))) spec) 2)
            ((eq (insn-name insn) 'lapc-d) 2)
            (t 0))))

  (defun cris-asm-encode-one (form pc labels)
    "Encode FORM at byte address PC -> list of 16-bit halfwords."
    (let* ((f (cris-expand-alias form))
           (insn (cris-asm-insn (symbol-name (car f))))
           (spec (cdr (insn-asm insn)))
           (operands (cdr f))
           (fields nil)
           (extra nil))
      (when (eq (insn-name insn) 'lapc-d)
        ;; (lapc-d r2 target)
        (unless (= (length operands) 2)
          (error "cris-assemble: lapc-d takes 2 operands (r2 target)"))
        (let* ((r2 (cris-check-uint (first operands) 4 "r2"))
               (v (second operands))
               (disp (if (symbolp v)
                         (- (or (cdr (assoc v labels)) (error "cris-assemble: no label ~S" v)) pc)
                         v))
               (u32 (ldb (byte 32 0) disp)))
          (return-from cris-asm-encode-one
            (list (isa-encode 'cris 'lapc-d :r2 r2)
                  (ldb (byte 16 0) u32)
                  (ldb (byte 16 16) u32)))))
      (unless (= (length spec) (length operands))
        (error "cris-assemble: ~A takes ~D operands, got ~D"
               (insn-name insn) (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (flet ((put (fn x) (setq fields (list* (intern (symbol-name fn) :keyword) x fields))))
                 (cond
                   ((symbolp s)
                    (let ((w (third (find s (insn-fields insn) :key #'first))))
                      (put s (cris-check-uint v w s))))
                   ((eq (car s) 'simm6) (put (second s) (cris-check-sint v 6 "simm6")))
                   ((eq (car s) 'simm8) (put (second s) (cris-check-sint v 8 "simm8")))
                   ((eq (car s) 'rel9)
                    (let* ((base (if (cris-v32-model-p) pc (+ pc 2)))
                           (disp (if (symbolp v)
                                     (- (or (cdr (assoc v labels)) (error "cris-assemble: no label ~S" v)) base)
                                     v)))
                      (unless (and (integerp disp) (evenp disp) (<= -256 disp 254))
                        (error "cris-assemble: rel9 offset ~S out of [-256, 254] even range" disp))
                      (let ((o (logior (logand disp #xFE) (ldb (byte 1 8) disp))))
                        (put (second s) o))))
                   ((eq (car s) 'rel16)
                    (let* ((base (if (cris-v32-model-p) pc (+ pc 4)))
                           (disp (if (symbolp v)
                                     (- (or (cdr (assoc v labels)) (error "cris-assemble: no label ~S" v)) base)
                                     v)))
                      (setq extra (list (cris-check-sint disp 16 "rel16")))))
                   ((eq (car s) 'rel32)
                    (let* ((disp (if (symbolp v)
                                     (- (or (cdr (assoc v labels)) (error "cris-assemble: no label ~S" v)) pc)
                                     v))
                           (u32 (ldb (byte 32 0) disp)))
                      (setq extra (list (ldb (byte 16 0) u32) (ldb (byte 16 16) u32)))))
                   ((eq (car s) 'abs32)
                    (let* ((addr (if (symbolp v)
                                     (or (cdr (assoc v labels)) (error "cris-assemble: no label ~S" v))
                                     v))
                           (u32 (ldb (byte 32 0) addr)))
                      (setq extra (list (ldb (byte 16 0) u32) (ldb (byte 16 16) u32)))))
                   (t (error "cris-assemble: bad :asm item ~S" s)))))
      (cons (apply #'isa-encode 'cris (insn-name insn) fields) extra)))

  (defun cris-assemble (program origin)
    "Assemble PROGRAM placed at byte address ORIGIN -> list of 16-bit halfwords."
    (let ((labels nil) (pc origin) (out nil))
      ;; Pass 1: collect labels
      (dolist (x program)
        (cond
          ((and x (symbolp x)) (push (cons x pc) labels))
          ((and (consp x) (eq (car x) :u16)) (incf pc 2))
          ((and (consp x) (eq (car x) :u32)) (incf pc 4))
          (t
           (let* ((f (cris-expand-alias x))
                  (insn (cris-asm-insn (symbol-name (car f)))))
             (incf pc (* 2 (1+ (cris-extra-words insn))))))))
      ;; Pass 2: emit halfwords
      (setq pc origin)
      (dolist (x program)
        (cond
          ((and x (symbolp x)) nil)
          ((and (consp x) (eq (car x) :u16))
           (push (ldb (byte 16 0) (second x)) out)
           (incf pc 2))
          ((and (consp x) (eq (car x) :u32))
           (let ((u32 (ldb (byte 32 0) (second x))))
             (push (ldb (byte 16 0) u32) out)
             (push (ldb (byte 16 16) u32) out)
             (incf pc 4)))
          (t
           (let ((hws (cris-asm-encode-one x pc labels)))
             (dolist (hw hws) (push hw out))
             (incf pc (* 2 (length hws)))))))
      (nreverse out))))
