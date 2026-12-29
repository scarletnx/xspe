;;;; defnds.lisp - NDS32 generated encoding registry and DEFNDS wrapper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *nds-encodings* nil "((name enc size ext syntax regs also) ...), last first")

  (defun nds-entry (name)
    (or (assoc name *nds-encodings*)
        (error "no NDS32 encoding ~S in src/isa/nds32/gen/opcodes.lisp" name)))

  (defun nds-encodings ()
    (reverse *nds-encodings*))

  (defun nds-extension-encodings (ext)
    "the encodings of extension EXT (:dsp, :audio ...)"
    (remove-if-not (lambda (e) (member ext (fourth e))) (nds-encodings)))

  (defun nds-scalar-encodings ()
    "All non-DSP / non-AUDIO encodings in gen/opcodes.lisp (386 instructions)."
    (remove-if (lambda (e) (or (member :dsp (fourth e)) (member :audio (fourth e))))
               (nds-encodings)))

  (defun nds-model-encodings ()
    "All encodings enabled by the active NDS32 model."
    (let ((m (isa-model 'nds32)))
      (remove-if-not (lambda (e) (model-has-all m (fourth e))) (nds-encodings)))))

(defmacro defndsenc (name enc &key (size 4) ext syntax regs also)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *nds-encodings*
           (cons (list ',name ,enc ,size ',ext ,syntax ',regs ',also)
                 (remove ',name *nds-encodings* :key #'first)))
     ',name))

(defmacro defnds (name &rest options-and-body)
  "Define NDS32 (32-bit or 16-bit) instruction NAME from gen/opcodes.lisp."
  (let* ((e (nds-entry name))
         (enc (second e))
         (size (third e))
         (ext (fourth e))
         (isa (if (= size 2) 'nds16 'nds32)))
    (if ext
        `(definsn ,isa ,name ,enc (:feature ,@ext) ,@options-and-body)
        `(definsn ,isa ,name ,enc ,@options-and-body))))
