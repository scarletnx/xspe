;;;; asm.lisp - an Xtensa assembler at compile time, for tests and programs, from the DEFXT encodings and their :asm operands.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (xtensa-labels forms org) -> the labels' addresses ((label . address) ...).
;;;; (xtensa-assemble forms org) -> the bytes of FORMS placed at ORG, in the
;;;; build's configuration (its instructions and its byte order). A form is
;;;;
;;;;   label                  a symbol: the address of the next byte
;;;;   (name operand ...)     the instruction NAME (a DEFXT) with its
;;;;                          operands in the assembler's order (its :asm)
;;;;   (.byte v ...)          bytes
;;;;   (.word v ...)          32-bit words (or labels) in the byte order
;;;;   (.align n)             zero bytes to the next multiple of N
;;;;
;;;; A register operand is a number or a symbol a0-a15, b0-b15, m0-m3, f0-f15. An
;;;; operand of :asm is one of
;;;;
;;;;   f                      the field F holds the value
;;;;   (:scale f k)           the value / K (an offset of a K-byte access)
;;;;   (:simm f) (:sscale f k)        a signed value (/ K), cut to F's width
;;;;   (:sub f k)             the value - K (SEXT, CLAMPS 7..22; EXTUI's mask)
;;;;   (:split hi lo)         the value's low bits in LO, the rest in HI
;;;;   (:neg32 hi lo)         32 - the value, split (SLLI)
;;;;   (:addin f)             ADDI.N's -1 (0) or 1..15
;;;;   (:movin hi lo)         MOVI.N's -32..95, its low 7 bits split
;;;;   (:b4const f) (:b4constu f)     the index of the value in the table
;;;;   (:pcrel f) (:pcrelu f) a label: target - (PC + 4), signed (unsigned)
;;;;   (:pcrel6 hi lo)        BEQZ.N's label: target - (PC + 4), 0..63, split
;;;;   (:call f)              a label: (target - ((PC & ~3) + 4)) / 4
;;;;   (:l32r f)              a label: (target - ((PC + 3) & ~3)) / 4
;;;;   (:l32e f)              L32E's -64..-4: (value + 64) / 4
;;;;   (:mx f) (:my f) (:mw f)        m0-m1, m2-m3 (as 0-1), m0-m3
;;;;
;;;; A value that does not fit its field is an error at compile time.

(in-package :isa.xtensa)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun xt-same-p (a b)
    (and (symbolp a) (symbolp b) (string= (symbol-name a) (symbol-name b))))

  (defun xt-asm-error (form fmt &rest args)
    (error "xtensa-assemble ~S: ~?" form fmt args))

  (defun xt-insn-of (name)
    "the instruction NAME of the build's configuration"
    (or (find name (isa-insn-list 'xtensa) :key #'insn-name :test #'xt-same-p)
        (error "xtensa-assemble: no instruction ~S in this configuration" name)))

  (defun xt-narrow-p (name) (let ((s (symbol-name name))) (and (> (length s) 2) (string= ".N" s :start2 (- (length s) 2)))))

  (defun xt-form-size (form addr)
    (cond ((symbolp form) 0)
          ((eq (first form) '.byte) (length (rest form)))
          ((eq (first form) '.word) (* 4 (length (rest form))))
          ((eq (first form) '.align) (mod (- addr) (second form)))
          ((xt-narrow-p (first form)) 2)
          (t 3)))

  (defun xt-reg-number (v)
    (cond ((integerp v) v)
          ((and (symbolp v) (> (length (symbol-name v)) 1)
                (member (char (symbol-name v) 0) '(#\A #\B #\M #\F))
                (every #'digit-char-p (subseq (symbol-name v) 1)))
           (parse-integer (symbol-name v) :start 1))
          (t nil)))

  (defun xt-value (v labels form)
    "operand V: a number, a register, or a label"
    (or (xt-reg-number v)
        (cdr (assoc v labels :test #'xt-same-p))
        (xt-asm-error form "~S is no number, register or label" v)))

  (defun xt-field-width (insn f)
    (or (third (find f (insn-fields insn) :key #'first :test #'xt-same-p))
        (error "xtensa-assemble: ~S has no field ~S" (insn-name insn) f)))

  (defun xt-operand-fields (insn spec v pc form)
    "-> ((field . value) ...) of operand SPEC with value V at PC"
    (labels ((fits (f x &optional signed)
               (let ((w (xt-field-width insn f)))
                 (unless (if signed (<= (- (ash 1 (1- w))) x (1- (ash 1 (1- w)))) (<= 0 x (1- (ash 1 w))))
                   (xt-asm-error form "~D does not fit the field ~(~A~) (~D bits~:[~;, signed~])" x f w signed))
                 (list (cons f (ldb (byte w 0) x)))))
             (exact (x k) (unless (= 0 (mod x k)) (xt-asm-error form "~D is not a multiple of ~D" x k)) (floor x k))
             (split (hi lo x)
               (let ((wl (xt-field-width insn lo)))
                 (append (fits lo (ldb (byte wl 0) x)) (fits hi (ash x (- wl)))))))
      (if (symbolp spec)
          (fits spec v)
          (destructuring-bind (kind f &rest more) spec
            (ecase kind
              (:scale (fits f (exact v (first more))))
              (:simm (fits f v t))
              (:sscale (fits f (exact v (first more)) t))
              (:sub (fits f (- v (first more))))
              (:split (let ((lo (first more)))
                        (if (getf (rest more) :signed)
                            (let ((w (+ (xt-field-width insn f) (xt-field-width insn lo))))
                              (unless (<= (- (ash 1 (1- w))) v (1- (ash 1 (1- w))))
                                (xt-asm-error form "~D does not fit ~D bits, signed" v w))
                              (split f lo (ldb (byte w 0) v)))
                            (split f lo v))))
              (:neg32 (unless (<= 1 v 31) (xt-asm-error form "shift ~D is not 1..31" v))
               (split f (first more) (- 32 v)))
              (:addin (cond ((= v -1) (fits f 0))
                            ((<= 1 v 15) (fits f v))
                            (t (xt-asm-error form "~D is not -1 or 1..15" v))))
              (:movin (unless (<= -32 v 95) (xt-asm-error form "~D is not -32..95" v))
               (split f (first more) (ldb (byte 7 0) v)))
              (:b4const (fits f (or (position v *b4const*) (xt-asm-error form "~D is no b4const" v))))
              (:b4constu (fits f (or (position v *b4constu*) (xt-asm-error form "~D is no b4constu" v))))
              (:pcrel (fits f (- v (+ pc 4)) t))
              (:pcrelu (fits f (- v (+ pc 4))))
              (:pcrel6 (let ((d (- v (+ pc 4))))
                         (unless (<= 0 d 63) (xt-asm-error form "the target is ~D bytes on, not 0..63" d))
                         (split f (first more) d)))
              (:call (fits f (exact (- v (+ (logandc2 pc 3) 4)) 4) t))
              (:l32r (fits f (exact (- v (logandc2 (+ pc 3) 3)) 4) t))
              (:l32e (unless (<= -64 v -4) (xt-asm-error form "~D is not -64..-4" v))
               (fits f (exact (+ v 64) 4)))
              (:mx (unless (<= 0 v 1) (xt-asm-error form "mx is m0 or m1")) (fits f v))
              (:my (unless (<= 2 v 3) (xt-asm-error form "my is m2 or m3")) (fits f (- v 2)))
              (:mw (fits f v)))))))

  (defun xt-assemble-insn (form pc labels)
    "-> the 24-bit word of instruction FORM at PC"
    (let* ((insn (xt-insn-of (first form)))
           (specs (rest (insn-asm insn)))
           (args (rest form))
           (w (insn-match insn)))
      (unless (= (length specs) (length args))
        (xt-asm-error form "~(~A~) takes ~D operands" (first form) (length specs)))
      (loop for spec in specs for a in args
            do (loop for (f . v) in (xt-operand-fields insn spec (xt-value a labels form) pc form)
                     for (nil pos width) = (find f (insn-fields insn) :key #'first :test #'xt-same-p)
                     do (setq w (dpb v (byte width pos) w))))
      w))

  (defun xt-word-bytes (w n big)
    "the first N bytes of the 24-bit word W in memory (defxt.lisp)"
    (if big
        (subseq (list (ldb (byte 8 16) w) (ldb (byte 8 8) w) (ldb (byte 8 0) w)) 0 n)
        (subseq (list (ldb (byte 8 0) w) (ldb (byte 8 8) w) (ldb (byte 8 16) w)) 0 n)))

  (defun xtensa-labels (forms org)
    "the labels of FORMS placed at ORG: ((label . address) ...)"
    (let ((labels nil) (addr org))
      (dolist (f forms)
        (when (symbolp f) (push (cons f addr) labels))
        (incf addr (xt-form-size f addr)))
      labels))

  (defun xtensa-assemble (forms org)
    "FORMS (header) as a list of bytes from ORG"
    (let ((labels (xtensa-labels forms org)) (addr org) (out nil) (big (xt-big-p)))
      (dolist (f forms)
        (unless (symbolp f)
          (case (first f)
            (.byte (dolist (b (rest f)) (push (ldb (byte 8 0) b) out)))
            (.word (dolist (v (rest f))
                     (let ((x (ldb (byte 32 0) (xt-value v labels f))))
                       (dolist (b (if big
                                      (list (ldb (byte 8 24) x) (ldb (byte 8 16) x) (ldb (byte 8 8) x) (ldb (byte 8 0) x))
                                      (list (ldb (byte 8 0) x) (ldb (byte 8 8) x) (ldb (byte 8 16) x) (ldb (byte 8 24) x))))
                         (push b out)))))
            (.align (dotimes (i (xt-form-size f addr)) (push 0 out)))
            (t (dolist (b (xt-word-bytes (xt-assemble-insn f addr labels) (xt-form-size f addr) big))
                 (push b out)))))
        (incf addr (xt-form-size f addr)))
      (nreverse out))))
