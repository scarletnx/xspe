;;;; defmn.lisp - MN10300/AM33 encoding table registry and declarative operand/instruction macros.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct (mn-enc (:conc-name mne-))
    name pattern op fmt len mach dual ops)

  (defvar *mn-encodings* nil "list of mn-enc from gen/opcodes.lisp, last defined first")

  (defun mn-encodings ()
    "every canonical encoding from gen/opcodes.lisp in source order"
    (reverse *mn-encodings*))

  (defun mn-mach-enabled-p (model mach)
    "true when encoding machine tag MACH is enabled on MODEL"
    (let ((feats (model-features model)))
      (ecase mach
        (:base t)
        (:am30 (member :am30 feats))
        (:am33 (member :am33 feats))
        (:am33-2 (member :am33-2 feats)))))

  (defun mn-encodings-for-model (model)
    (remove-if-not (lambda (e) (mn-mach-enabled-p model (mne-mach e))) (mn-encodings)))

  (defun mn-encodings-for-op (op)
    (remove-if-not (lambda (e) (eq (mne-op e) op)) (mn-encodings)))

  (defun mn-mem-op-p (spec)
    (member (first spec) '(:mem :mem2 :meminc :meminc2)))

  (defun mn-fp-double-op-p (spec)
    (eq (first spec) :fdreg))

  (defun mn-fs-idx-expr (spec)
    (let ((lo (second spec)) (hi (third spec)))
      (if (eq (first spec) :fsacc)
          `(logior (ash (ldb (byte 1 ,hi) insn) 2) (ldb (byte 2 ,lo) insn))
          `(logior (ash (ldb (byte 1 ,hi) insn) 4) (ldb (byte 4 ,lo) insn)))))

  (defun mn-eval-atom (spec)
    "form evaluating atomic operand SPEC to u32 (or u64 for :fdreg)"
    (ecase (first spec)
      (:sp `(mn10300-sp cpu))
      (:usp `(mn10300-usp cpu))
      (:ssp `(mn10300-ssp cpu))
      (:msp `(mn10300-msp cpu))
      (:pc `(mn10300-pc cpu))
      (:psw `(logand (mn10300-epsw cpu) #xFFFF))
      (:epsw `(mn10300-epsw cpu))
      (:mdr `(mn10300-mdr cpu))
      (:fpcr `(mn10300-fpcr cpu))
      (:dreg `(dreg (ldb (byte 2 ,(second spec)) insn)))
      (:areg `(areg (ldb (byte 2 ,(second spec)) insn)))
      (:rreg `(rreg (ldb (byte 4 ,(second spec)) insn)))
      (:xrreg `(mn-get-xr cpu (ldb (byte 4 ,(second spec)) insn)))
      (:fsreg `(reg fs ,(mn-fs-idx-expr spec)))
      (:fsacc `(reg fs ,(mn-fs-idx-expr spec)))
      (:fdreg `(mn-get-fd cpu ,(mn-fs-idx-expr spec)))
      (:imm4 `(ldb (byte 4 ,(second spec)) insn))
      (:simm4 `(wrap 32 (sext 4 (ldb (byte 4 ,(second spec)) insn))))
      (:imm8 `(ldb (byte 8 ,(second spec)) insn))
      (:simm8 `(wrap 32 (sext 8 (ldb (byte 8 ,(second spec)) insn))))
      (:pcrel8 `(wrap 32 (sext 8 (ldb (byte 8 ,(second spec)) insn))))
      (:imm8-mem `(mn-rd8 (+ (mn10300-pc cpu) ,(second spec))))
      (:regs `(ldb (byte 8 ,(second spec)) insn))
      (:regs-mem `(mn-rd8 (+ (mn10300-pc cpu) ,(second spec))))
      (:imm16 `(mn-rd16 (+ (mn10300-pc cpu) ,(second spec))))
      (:simm16 `(wrap 32 (sext 16 (mn-rd16 (+ (mn10300-pc cpu) ,(second spec))))))
      (:pcrel16 `(wrap 32 (sext 16 (mn-rd16 (+ (mn10300-pc cpu) ,(second spec))))))
      (:imm24 `(mn-rd24 (+ (mn10300-pc cpu) ,(second spec))))
      (:simm24 `(wrap 32 (sext 24 (mn-rd24 (+ (mn10300-pc cpu) ,(second spec))))))
      (:imm32 `(mn-rd32 (+ (mn10300-pc cpu) ,(second spec))))
      (:pcrel32 `(mn-rd32 (+ (mn10300-pc cpu) ,(second spec))))))

  (defun mn-write-atom (spec val)
    "form writing VAL into atomic destination operand SPEC"
    (ecase (first spec)
      (:sp `(setf (mn10300-sp cpu) (wrap 32 ,val)))
      (:usp `(setf (mn10300-usp cpu) (wrap 32 ,val)))
      (:ssp `(setf (mn10300-ssp cpu) (wrap 32 ,val)))
      (:msp `(setf (mn10300-msp cpu) (wrap 32 ,val)))
      (:psw `(setf (mn10300-epsw cpu)
                   (logior (logand (mn10300-epsw cpu) #xFFFF0000)
                           (logand (wrap 32 ,val) #xFFFF))))
      (:epsw `(setf (mn10300-epsw cpu) (wrap 32 ,val)))
      (:mdr `(setf (mn10300-mdr cpu) (wrap 32 ,val)))
      (:fpcr `(setf (mn10300-fpcr cpu) (wrap 32 ,val)))
      (:dreg `(set-dreg (ldb (byte 2 ,(second spec)) insn) ,val))
      (:areg `(set-areg (ldb (byte 2 ,(second spec)) insn) ,val))
      (:rreg `(set-rreg (ldb (byte 4 ,(second spec)) insn) ,val))
      (:xrreg `(mn-set-xr cpu (ldb (byte 4 ,(second spec)) insn) (wrap 32 ,val)))
      (:fsreg `(set-reg fs ,(mn-fs-idx-expr spec) (wrap 32 ,val)))
      (:fsacc `(set-reg fs ,(mn-fs-idx-expr spec) (wrap 32 ,val)))
      (:fdreg `(mn-set-fd cpu ,(mn-fs-idx-expr spec) (wrap 64 ,val)))))

  (defun mn-ea-expr (spec)
    "effective address u32 of a memory operand (:mem/:mem2/:meminc/:meminc2)"
    (ecase (first spec)
      (:mem `(wrap 32 ,(mn-eval-atom (second spec))))
      (:mem2 `(wrap 32 (+ ,(mn-eval-atom (second spec)) ,(mn-eval-atom (third spec)))))
      (:meminc `(wrap 32 ,(mn-eval-atom (second spec))))
      (:meminc2 `(wrap 32 ,(mn-eval-atom (second spec))))))

  (defun mn-read-mem (addr width)
    (ecase width
      (8 `(mn-rd8 ,addr))
      (16 `(mn-rd16 ,addr))
      (32 `(mn-rd32 ,addr))
      (64 `(logior (wrap 64 (mn-rd32 ,addr))
                   (ash (wrap 64 (mn-rd32 (wrap 32 (+ ,addr 4)))) 32)))))

  (defun mn-write-mem (addr val width)
    (ecase width
      (8 `(mn-wr8 ,addr ,val))
      (16 `(mn-wr16 ,addr ,val))
      (32 `(mn-wr32 ,addr ,val))
      (64 (let ((a (gensym "A")) (v (gensym "V")))
            `(let ((,a (wrap 32 ,addr)) (,v (wrap 64 ,val)))
               (declare (type u32 ,a) (type u64 ,v))
               (mn-wr32 ,a (wrap 32 ,v))
               (mn-wr32 (wrap 32 (+ ,a 4)) (wrap 32 (ash ,v -32))))))))

  (defun mn-read-op (spec &optional (width 32))
    "read operand SPEC (handling memory indirection and post-increment)"
    (case (first spec)
      ((:mem :mem2)
       (mn-read-mem (mn-ea-expr spec) width))
      (:meminc
       (let ((a (gensym "A")) (v (gensym "V")) (step (/ width 8)))
         `(let* ((,a (wrap 32 ,(mn-eval-atom (second spec))))
                 (,v ,(mn-read-mem a width)))
            (declare (type u32 ,a))
            ,(mn-write-atom (second spec) `(wrap 32 (+ ,a ,step)))
            ,v)))
      (:meminc2
       (let ((a (gensym "A")) (inc (gensym "INC")) (v (gensym "V")))
         `(let* ((,a (wrap 32 ,(mn-eval-atom (second spec))))
                 (,inc (wrap 32 ,(mn-eval-atom (third spec))))
                 (,v ,(mn-read-mem a width)))
            (declare (type u32 ,a ,inc))
            ,(mn-write-atom (second spec) `(wrap 32 (+ ,a ,inc)))
            ,v)))
      (t (mn-eval-atom spec))))

  (defun mn-write-op (spec val &optional (width 32))
    "write VAL to operand SPEC (handling memory indirection and post-increment)"
    (case (first spec)
      ((:mem :mem2)
       (mn-write-mem (mn-ea-expr spec) val width))
      (:meminc
       (let ((a (gensym "A")) (step (/ width 8)))
         `(let ((,a (wrap 32 ,(mn-eval-atom (second spec)))))
            (declare (type u32 ,a))
            ,(mn-write-mem a val width)
            ,(mn-write-atom (second spec) `(wrap 32 (+ ,a ,step))))))
      (:meminc2
       (let ((a (gensym "A")) (inc (gensym "INC")))
         `(let ((,a (wrap 32 ,(mn-eval-atom (second spec))))
                (,inc (wrap 32 ,(mn-eval-atom (third spec)))))
            (declare (type u32 ,a ,inc))
            ,(mn-write-mem a val width)
            ,(mn-write-atom (second spec) `(wrap 32 (+ ,a ,inc))))))
      (t (mn-write-atom spec val))))

  (defun mn-dst-flags-p (spec)
    "true if writing destination SPEC updates PSW condition flags on arithmetic ops"
    (member (first spec) '(:dreg :rreg))))

(defmacro defmnenc (name pattern &key op fmt len mach dual ops)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *mn-encodings*
           (cons (make-mn-enc :name ',name :pattern ,pattern :op ,op
                              :fmt ,fmt :len ,len :mach ,mach :dual ,dual :ops ',ops)
                 (remove ',name *mn-encodings* :key #'mne-name)))
     ',name))

(defmacro defmn-family (op builder-fn)
  "instantiate definsn across every loaded model for each encoding whose :op is OP,
   calling BUILDER-FN on the mn-enc to produce its body forms"
  (let* ((op-kw (intern (symbol-name op) :keyword))
         (entries (mn-encodings-for-op op-kw))
         (fn (symbol-function builder-fn)))
    (unless entries
      (error "DEFMN-FAMILY ~S: no encodings in gen/opcodes.lisp" op-kw))
    `(progn
       ,@(loop for m in (mn-models)
               for isa = (mn-model-isa m)
               append
               (loop for e in entries
                     when (mn-mach-enabled-p m (mne-mach e))
                     collect
                     (let ((forms (funcall fn e)))
                       `(definsn ,isa ,(mne-name e) ,(mne-pattern e)
                          (block mn-sem
                            (setf (mn10300-npc cpu) (wrap 32 (+ (mn10300-pc cpu) ,(mne-len e))))
                            ,@forms
                            0)))))
       ',op)))
