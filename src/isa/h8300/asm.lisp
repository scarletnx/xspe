;;;; asm.lisp - compile-time H8/300 family assembler for tests, from the generated encodings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (h8300-assemble model forms org) -> list of big-endian bytes of FORMS placed at ORG.
;;;; Each form is:
;;;;   label                    symbol recording current address
;;;;   (.word w) (.long v)      raw 16-bit / 32-bit big-endian data
;;;;   (name f... [:w16 x] [:w32 x] [:rel8 lbl] [:rel16 lbl])
;;;;                            instruction NAME (gen/opcodes.lisp), field values in MSB-first order,
;;;;                            followed by any trailing 16-bit or 32-bit extension words.

(in-package :isa.h8300)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun h8-asm-emit16 (w out)
    (push (ldb (byte 8 8) w) out)
    (push (ldb (byte 8 0) w) out)
    out)

  (defun h8-asm-size (form model)
    (cond
      ((symbolp form) 0)
      ((eq (first form) '.byte) 1)
      ((eq (first form) '.word) 2)
      ((eq (first form) '.long) 4)
      (t
       (let* ((e (h8300-encoding-entry (first form) model))
              (sz (* (fourth e) 2)))
         (unless e (error "h8300-assemble: unknown ~S in ~S" (first form) model))
         (let ((rest (rest form)))
           (loop while rest
                 do (let ((x (pop rest)))
                      (cond ((member x '(:w16 :rel16)) (incf sz 2) (pop rest))
                            ((eq x :w32) (incf sz 4) (pop rest))
                            ((eq x :rel8) (pop rest))))))
         sz))))

  (defun h8300-assemble (model forms org)
    (let ((labels nil) (addr org) (out nil) (isa (h8300-model-isa model)))
      (dolist (f forms)
        (when (symbolp f) (push (cons f addr) labels))
        (incf addr (h8-asm-size f model)))
      (setq addr org)
      (dolist (f forms)
        (cond
          ((symbolp f) nil)
          ((eq (first f) '.byte) (push (ldb (byte 8 0) (second f)) out) (incf addr 1))
          ((eq (first f) '.word) (setq out (h8-asm-emit16 (second f) out)) (incf addr 2))
          ((eq (first f) '.long)
           (let ((v (ldb (byte 32 0) (second f))))
             (setq out (h8-asm-emit16 (ldb (byte 16 16) v) out))
             (setq out (h8-asm-emit16 (ldb (byte 16 0) v) out))
             (incf addr 4)))
          (t
           (let* ((name (first f))
                  (e (h8300-encoding-entry name model))
                  (opwords (fourth e))
                  (insn (find-insn isa name))
                  (word (insn-match insn))
                  (fvals nil) (exts nil) (p (rest f)))
             (loop while p
                   do (let ((x (pop p)))
                        (cond ((member x '(:w16 :w32 :rel16 :rel8))
                               (push (cons x (pop p)) exts))
                              (t (push x fvals)))))
             (setq fvals (nreverse fvals) exts (nreverse exts))
             (let ((sz (h8-asm-size f model)))
               ;; resolve :rel8 into first disp field if present
               (let ((r8 (assoc :rel8 exts)))
                 (when r8
                   (let ((to (cdr (assoc (cdr r8) labels))))
                     (unless to (error "h8300-assemble: no label ~S" (cdr r8)))
                     (let* ((d (- to (+ addr 2)))
                            (field (first (insn-fields insn))))
                       (setq fvals (list (if (= (third field) 7) (ash d -1) d)))))))
               (unless (= (length fvals) (length (insn-fields insn)))
                 (error "h8300-assemble: ~S expects ~D fields ~S, got ~D"
                        name (length (insn-fields insn)) (mapcar #'first (insn-fields insn)) (length fvals)))
               (loop for (nil pos width) in (insn-fields insn)
                     for v in fvals
                     do (setq word (dpb v (byte width pos) word)))
               (setq out (h8-asm-emit16 (ldb (byte 16 16) word) out))
               (when (= opwords 2)
                 (setq out (h8-asm-emit16 (ldb (byte 16 0) word) out)))
               (dolist (ex exts)
                 (case (car ex)
                   (:w16 (setq out (h8-asm-emit16 (ldb (byte 16 0) (cdr ex)) out)))
                   (:w32 (let ((v (ldb (byte 32 0) (cdr ex))))
                           (setq out (h8-asm-emit16 (ldb (byte 16 16) v) out))
                           (setq out (h8-asm-emit16 (ldb (byte 16 0) v) out))))
                   (:rel16
                    (let ((to (cdr (assoc (cdr ex) labels))))
                      (unless to (error "h8300-assemble: no label ~S" (cdr ex)))
                      (setq out (h8-asm-emit16 (ldb (byte 16 0) (- to (+ addr sz))) out))))))
               (incf addr sz))))))
      (nreverse out))))
