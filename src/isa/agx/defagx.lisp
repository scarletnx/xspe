;;;; defagx.lisp - the AGX shader ISA's tables (gen/isa.lisp): their forms, their lookups, the decoder and the encoder they make.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ISA's words are those of Mesa's AGX2.xml ([MESAAGX] src/asahi/isa), which tools/agxgen writes as
;;;; data: DEFAGX-ENUM (an enumeration of a modifier's values), DEFAGX-ENCODING (how an operand's bits read:
;;;; cases tried in order, each fixed bits, at most one immediate, its modifiers and properties) and
;;;; DEFAGX-INSN (an instruction: its lengths in bytes, the bit that picks the long form, its fixed bits, the
;;;; bits two parts share, its destinations, sources, modifiers and immediates, each a bit list from its low
;;;; end up). Nothing here is typed from Mesa's code: the forms are the file's data, the rules isa.py's (the
;;;; generator's header).
;;;;
;;;; Bits are LSB-0 from the instruction's first byte (a word is little-endian). An instruction of two
;;;; lengths is long when its length bit is 1; in the short form the bits past its length are not the
;;;; instruction's, and read as 0 (a fixed bit there, funop's opcode bits 32-33, must then be 0).
;;;;
;;;; At build time (macros, no run-time tables):
;;;;   (agx-decode-index WORD)   the index (DEFAGX-INSN order, from 0) of the instruction WORD (the bytes at the
;;;;                             pc as a 128-bit little-endian integer) starts with, or -1: one COND, the most
;;;;                             specific encoding first (the most fixed bits; the first defined among equals),
;;;;                             as core's decode trees choose (src/core/isa.lisp)
;;;;   (agx-insn-length INDEX WORD)  its length in bytes
;;;;   (agx-word NAME :dests (OP ...) :srcs (OP ...) :mods ((NAME V) ...) :imms ((NAME V) ...))
;;;;                             the long form of instruction NAME (its length: (agx-word-bytes NAME)), each
;;;;                             value a run-time form; an operand OP is (CASE V KEY V ...): CASE the name of
;;;;                             the immediate of the encoding's case to use (:reg :uniform :imm ...), then its
;;;;                             modifiers by name (:size32 1, :sx 1, :hint 1) and :size 16, 32 or 64 to pick
;;;;                             among cases of one immediate by their size property. A case not found, a value
;;;;                             that cannot fit, a part not given are refused when the kit is built.
;;;; At compile time: (agx-decode-ct INTEGER) -> the instruction's spec, (agx-encode-ct ...) as AGX-WORD on
;;;; constants.

(in-package :isa.agx)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *agx-enums* nil "((kind name ((value name . plist) ...)) ...), the last first")
  (defvar *agx-encodings* nil "((name case ...) ...), each case a plist: :exact (mask . value) :imm :mods :props")
  (defvar *agx-insns* nil "((name . plist) ...), the last first")

  (defun agx-model ()
    "the build's AGX model (model/<name>.lisp): its name"
    (let ((ms (family-models 'agx :gpu)))
      (cond ((null ms) (error "no AGX model is loaded (src/isa/agx/model/<name>.lisp)"))
            ((cdr ms) (error "two AGX models are loaded (~{~(~A~)~^, ~}): a build has one" ms))
            (t (first ms)))))

  (defun agx-model-prop (key)
    "KEY of the build's model (model/<name>.lisp), an error when it has none"
    (let ((v (model-prop (agx-model) key)))
      (unless v (error "the AGX model ~(~A~) has no ~S" (agx-model) key))
      v))

  (defun agx-insn-list () (reverse *agx-insns*))
  (defun agx-insn-names () (mapcar #'first (agx-insn-list)))
  (defun agx-insn-count () (length *agx-insns*))

  (defun agx-insn (name)
    "the spec (name . plist) of instruction NAME"
    (or (assoc name *agx-insns* :test #'string=)
        (error "AGX has no instruction ~S (gen/isa.lisp)" name)))

  (defun agx-insn-index (name)
    (or (position name (agx-insn-names) :test #'string=) (error "AGX has no instruction ~S" name)))

  (defun agx-index-name (index) (first (nth index (agx-insn-list))))

  (defun agx-encoding (name)
    "the cases of operand encoding NAME"
    (or (rest (assoc name *agx-encodings* :test #'string=))
        (error "AGX has no operand encoding ~S (gen/isa.lisp)" name)))

  (defun agx-enum (kind)
    (or (find kind *agx-enums* :key #'first :test #'string=) (error "AGX has no enumeration of kind ~S" kind)))

  (defun agx-enum-value (kind name)
    "the value of NAME in the enumeration of KIND"
    (let ((v (find name (third (agx-enum kind)) :key #'second :test #'string=)))
      (unless v
        (error "the AGX enumeration ~S has no ~S (it has ~{~A~^ ~})" kind name (mapcar #'second (third (agx-enum kind)))))
      (first v)))

  (defun agx-enum-name (kind value)
    (second (find value (third (agx-enum kind)) :key #'first)))

  (defun agx-prop (spec key) (getf (rest spec) key))

  ;; ---- bit lists: ((lo hi) ...) from the field's low end up

  (defun agx-bits-width (bits) (loop for (lo hi) in bits sum (1+ (- hi lo))))

  (defun agx-extract-ct (word bits)
    (let ((v 0) (at 0))
      (loop for (lo hi) in bits
            do (setq v (logior v (ash (ldb (byte (1+ (- hi lo)) lo) word) at)))
               (incf at (1+ (- hi lo))))
      v))

  (defun agx-deposit-ct (value bits)
    "VALUE's bits at the places of BITS (a word with only them); a VALUE wider than BITS is an error"
    (unless (< -1 value (ash 1 (agx-bits-width bits)))
      (error "~D does not fit the ~D bits ~S" value (agx-bits-width bits) bits))
    (let ((w 0) (at 0))
      (loop for (lo hi) in bits
            do (setq w (logior w (ash (ldb (byte (1+ (- hi lo)) at) value) lo)))
               (incf at (1+ (- hi lo))))
      w))

  (defun agx-extract-form (word bits)
    "a form of the field BITS of the integer form WORD (a symbol)"
    (let ((at 0) (parts nil))
      (loop for (lo hi) in bits
            for w = (1+ (- hi lo))
            do (push (if (= at 0) `(ldb (byte ,w ,lo) ,word) `(ash (ldb (byte ,w ,lo) ,word) ,at)) parts)
               (incf at w))
      (if (cdr parts) `(logior ,@(nreverse parts)) (first parts))))

  (defun agx-deposit-form (value bits)
    "a form of the bits of the integer form VALUE (a symbol) at the places of BITS, in 128 bits"
    (let ((at 0) (parts nil))
      (loop for (lo hi) in bits
            for w = (1+ (- hi lo))
            do (push `(ash (the (unsigned-byte 128) (ldb (byte ,w ,at) ,value)) ,lo) parts)
               (incf at w))
      (if (cdr parts) `(logior ,@(nreverse parts)) (first parts))))

  ;; ---- the decoder

  (defun agx-mask-bits (n) (ash 1 n))
  (defun agx-specificity (spec) (logcount (car (agx-prop spec :exact))))

  (defun agx-decode-order ()
    "the instructions with their indices, the most specific first (the first defined among equals)"
    (stable-sort (loop for s in (agx-insn-list) for i from 0 collect (cons i s))
                 #'> :key (lambda (x) (agx-specificity (cdr x)))))

  (defun agx-match-form (spec word)
    "a form that is true when WORD (a symbol) starts with SPEC's instruction, in the form its length bit picks"
    (destructuring-bind (mask . value) (agx-prop spec :exact)
      (let* ((lengths (agx-prop spec :lengths)) (lb (agx-prop spec :length-bit))
             (long-test `(= (logand ,word ,mask) ,value)))
        (if (and (cdr lengths) (>= lb 0))
            (let* ((short (* 8 (first lengths))) (smask (logand mask (1- (ash 1 short)))))
              `(if (logbitp ,lb ,word)
                   ,long-test
                   ,(if (/= (logand value (lognot (1- (ash 1 short)))) 0)
                        nil
                        `(= (logand ,word ,smask) ,value))))
            long-test))))

  (defun agx-length-ct (spec word)
    (let ((lengths (agx-prop spec :lengths)) (lb (agx-prop spec :length-bit)))
      (if (and (cdr lengths) (>= lb 0) (logbitp lb word)) (second lengths) (first lengths))))

  (defun agx-decode-ct (word)
    "the spec of the instruction WORD starts with, or nil"
    (dolist (x (agx-decode-order) nil)
      (destructuring-bind (mask . value) (agx-prop (cdr x) :exact)
        (let* ((len (agx-length-ct (cdr x) word))
               (w (logand word (1- (ash 1 (* 8 len))))))
          (when (= (logand w mask) value) (return (cdr x)))))))

  ;; ---- the encoder

  (defun agx-size-of-props (props)
    (cond ((assoc "size64" props :test #'string=) 64)
          ((assoc "size32" props :test #'string=) 32)
          ((assoc "size16" props :test #'string=) 16)
          (t nil)))

  (defun agx-count-of-props (props)
    (let ((p (assoc "count" props :test #'string=)))
      (and p (second p))))

  (defun agx-pick-case (encoding imm-name keys)
    "the first case of ENCODING whose immediate is IMM-NAME (or :none for a case without an immediate), whose
     size/prop-count properties agree with :size/:prop-count in KEYS and that has every modifier KEYS names"
    (let ((size (getf keys :size)) (cnt (getf keys :prop-count))
          (named (loop for (k nil) on keys by #'cddr unless (member k '(:size :prop-count)) collect k)))
      (or (find-if (lambda (c)
                     (let ((imm (getf c :imm))
                           (ps (agx-size-of-props (getf c :props)))
                           (pc (agx-count-of-props (getf c :props))))
                       (and (if (eq imm-name :none) (null imm) (and imm (string-equal (first imm) (string imm-name))))
                            (or (null size) (null ps) (= size ps))
                            (or (null cnt) (and pc (= cnt pc)))
                            (every (lambda (k) (find (string-downcase (symbol-name k)) (getf c :mods)
                                                     :key #'first :test #'string=))
                                   named))))
                   (agx-encoding encoding))
          (error "the AGX encoding ~S has no case of immediate ~A~@[ of size ~D~]~@[ of count ~D~] with ~{~(~A~)~^, ~}"
                 encoding imm-name size cnt named))))

  (defun agx-operand-forms (encoding op)
    "(fixed . forms): the operand OP's value in ENCODING as fixed bits and value forms (each in the operand's
     own bits)"
    (destructuring-bind (case-name value &rest keys) op
      (let* ((c (agx-pick-case encoding case-name keys))
             (imm (getf c :imm)) (forms nil))
        (when imm
          (let ((shift (third imm)) (bits (fourth imm)))
            (push (agx-deposit-form (if (= shift 0) value `(ash ,value ,(- shift))) bits) forms)))
        (loop for (k v) on keys by #'cddr
              unless (member k '(:size :prop-count))
                do (let ((m (find (string-downcase (symbol-name k)) (getf c :mods) :key #'first :test #'string=)))
                     (push (agx-deposit-form v (third m)) forms)))
        ;; a modifier not given takes its enumeration's default (a register's hint: none, 1; never 0, which
        ;; with size32 0 would be the immediate's case)
        (dolist (m (getf c :mods))
          (unless (getf keys (intern (string-upcase (first m)) :keyword))
            (let ((dv (agx-enum-default (second m))))
              (when dv (push (agx-deposit-ct dv (third m)) forms)))))
        (cons (cdr (getf c :exact)) forms))))

  (defun agx-enum-default (kind)
    "the default value of the enumeration of KIND, or nil (no such enumeration, or none marked)"
    (let ((e (find kind *agx-enums* :key #'first :test #'string=)))
      (and e (first (find-if (lambda (v) (getf (cddr v) :default)) (third e))))))

  (defun agx-word-forms (name &key dests srcs mods imms)
    "(fixed . forms) of instruction NAME's long form: its fixed bits and length bit, then a form for each part"
    (let* ((spec (agx-insn name))
           (fixed (cdr (agx-prop spec :exact)))
           (forms nil))
      (when (and (cdr (agx-prop spec :lengths)) (>= (agx-prop spec :length-bit) 0))
        (setq fixed (logior fixed (ash 1 (agx-prop spec :length-bit)))))
      (flet ((operands (key given)
               (let ((specs (agx-prop spec key)))
                 (unless (= (length specs) (length given))
                   (error "~A has ~D ~(~A~), ~D given" name (length specs) key (length given)))
                 (loop for s in specs for op in given
                       do (destructuring-bind (ofixed . oforms) (agx-operand-forms (first s) op)
                            ;; the operand's own word: its fixed value and its forms, placed at the
                            ;; operand's bits in the instruction
                            (let ((g (gensym "OP")))
                              (push `(let ((,g (logior ,ofixed ,@oforms))) ,(agx-deposit-form g (second s))) forms)))))))
        (operands :dests dests)
        (operands :srcs srcs))
      (flet ((named (key given)
               (loop for (n v) in given
                     do (let ((p (find n (agx-prop spec key) :key #'first :test #'string=)))
                          (unless p (error "~A has no ~(~A~) ~S (it has ~{~A~^ ~})" name key n
                                           (mapcar #'first (agx-prop spec key))))
                          (let ((bits (if (eq key :imms) (fourth p) (third p)))
                                (shift (if (eq key :imms) (third p) 0)))
                            (push (agx-deposit-form (if (= shift 0) v `(ash ,v ,(- shift))) bits) forms))))))
        (named :mods mods)
        (named :imms imms)
        ;; an instruction's modifier not given takes its enumeration's default
        (dolist (m (agx-prop spec :mods))
          (unless (find (first m) mods :key #'first :test #'string=)
            (let ((dv (agx-enum-default (second m))))
              (when dv (push (agx-deposit-ct dv (third m)) forms))))))
      (cons fixed (nreverse forms))))

  (defun agx-word-bytes (name)
    (car (last (agx-prop (agx-insn name) :lengths))))

  (defun agx-encode-ct (name &rest args)
    "AGX-WORD at compile time: every value a constant"
    (destructuring-bind (fixed . forms) (apply #'agx-word-forms name args)
      (logior fixed (reduce #'logior (mapcar #'eval forms) :initial-value 0)))))

(defmacro defagx-enum (kind name values)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *agx-enums* (cons '(,kind ,name ,values) (remove ,kind *agx-enums* :key #'first :test #'string=)))
     ,kind))

(defmacro defagx-encoding (name &rest cases)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *agx-encodings* (cons '(,name ,@cases) (remove ,name *agx-encodings* :key #'first :test #'string=)))
     ,name))

(defmacro defagx-insn (name &rest plist)
  (when (assoc name *agx-insns* :test #'string=) (error "the AGX instruction ~S twice" name))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *agx-insns* (cons '(,name ,@plist) *agx-insns*))
     ,name))

(defmacro agx-decode-index (word)
  (let ((w (gensym "W")))
    `(let ((,w ,word))
       (declare (type (unsigned-byte 128) ,w))
       (cond ,@(mapcar (lambda (x) `(,(agx-match-form (cdr x) w) ,(car x))) (agx-decode-order))
             (t -1)))))

(defmacro agx-insn-length (index word)
  (let ((w (gensym "W")))
    `(let ((,w ,word))
       (declare (type (unsigned-byte 128) ,w) (ignorable ,w))
       (case ,index
         ,@(loop for s in (agx-insn-list) for i from 0
                 collect (let ((ls (agx-prop s :lengths)) (lb (agx-prop s :length-bit)))
                           `(,i ,(if (and (cdr ls) (>= lb 0))
                                     `(if (logbitp ,lb ,w) ,(second ls) ,(first ls))
                                     (first ls)))))
         (t 2)))))

(defmacro agx-word (name &rest args)
  "the long form of instruction NAME (the header): a 128-bit word"
  (destructuring-bind (fixed . forms) (apply #'agx-word-forms name args)
    `(the (unsigned-byte 128) (logior ,fixed ,@forms))))

(defmacro agx-model-param (key) (agx-model-prop key))

(defmacro agx-word-length (name) (agx-word-bytes name))
