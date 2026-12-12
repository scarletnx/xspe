;;;; defep.lisp - Epiphany encoding registry and field extraction helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.epiphany)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct (ep-enc (:conc-name epe-))
    name pattern len mnem fields)

  (defvar *ep-encodings* nil "list of ep-enc from gen/opcodes.lisp, last defined first")

  (defun ep-encodings ()
    (reverse *ep-encodings*))

  (defun ep-find-enc (name)
    (or (find name *ep-encodings* :key #'epe-name)
        (error "unknown Epiphany encoding ~S" name)))

  ;; Field extractors for 16-bit and 32-bit LE fetch word INSN
  (defun ep-rd-expr (e)
    (if (member :f-rd6 (epe-fields e))
        '(logior (ash (ldb (byte 3 29) insn) 3) (ldb (byte 3 13) insn))
        '(ldb (byte 3 13) insn)))

  (defun ep-rn-expr (e)
    (if (member :f-rn6 (epe-fields e))
        '(logior (ash (ldb (byte 3 26) insn) 3) (ldb (byte 3 10) insn))
        '(ldb (byte 3 10) insn)))

  (defun ep-rm-expr (e)
    (if (member :f-rm6 (epe-fields e))
        '(logior (ash (ldb (byte 3 23) insn) 3) (ldb (byte 3 7) insn))
        '(ldb (byte 3 7) insn)))

  (defun ep-sn-expr (e)
    (if (member :f-sn6 (epe-fields e))
        '(logior (ash (ldb (byte 3 26) insn) 3) (ldb (byte 3 10) insn))
        '(ldb (byte 3 10) insn)))

  (defun ep-disp-expr (e)
    (cond
      ((member :f-disp11 (epe-fields e))
       '(logior (ash (ldb (byte 8 16) insn) 3) (ldb (byte 3 7) insn)))
      ((member :f-disp3 (epe-fields e))
       '(ldb (byte 3 7) insn))
      (t 0)))

  (defun ep-sdisp-expr (e)
    (cond
      ((member :f-sdisp11 (epe-fields e))
       '(wrap 32 (sext 11 (logior (ash (ldb (byte 8 16) insn) 3) (ldb (byte 3 7) insn)))))
      ((member :f-sdisp3 (epe-fields e))
       '(wrap 32 (sext 3 (ldb (byte 3 7) insn))))
      (t 0)))

  (defun ep-imm-expr (e)
    (cond
      ((member :f-imm16 (epe-fields e))
       '(logior (ash (ldb (byte 8 20) insn) 8) (ldb (byte 8 5) insn)))
      ((member :f-imm8 (epe-fields e))
       '(ldb (byte 8 5) insn))
      (t 0)))

  (defun ep-br-disp-expr (e)
    (if (member :f-simm24 (epe-fields e))
        '(wrap 32 (ash (sext 24 (ldb (byte 24 8) insn)) 1))
        '(wrap 32 (ash (sext 8 (ldb (byte 8 8) insn)) 1)))))

(defmacro defepenc (name pattern &key len mnem fields)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *ep-encodings*
           (cons (make-ep-enc :name ',name :pattern ,pattern :len ,len :mnem ,mnem :fields ',fields)
                 (remove ',name *ep-encodings* :key #'epe-name)))
     ',name))

(defmacro defep (names builder-fn)
  "instantiate definsn across every Epiphany model for each encoding name in NAMES"
  (let ((fn (symbol-function builder-fn)))
    `(progn
       ,@(loop for m in (ep-models)
               for isa = (ep-model-isa m)
               append
               (loop for nm in names
                     for e = (ep-find-enc nm)
                     collect
                     `(definsn ,isa ,(epe-name e) ,(epe-pattern e)
                        (block ep-sem
                          (setf (ep-npc cpu) (wrap 32 (+ (ep-pc cpu) ,(epe-len e))))
                          ,@(funcall fn e)
                          0)))))))
