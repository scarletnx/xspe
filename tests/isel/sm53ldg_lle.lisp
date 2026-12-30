;;;; sm53ldg_lle.lisp - SM53's LDG through the SPIR-V translator, its bodies expanded as in an lle build.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; There a misaligned LDG faults (GLOBAL-ALIGNED, src/isa/nvsass/sm53-ldst.lisp), which a shader cannot: the
;;;; translator takes the load as aligned. Loaded after sm53_llemodel.lisp; sm53ldg.lisp has no build model.

(in-package :isel)

(define-spv-translator sm53ldglle :isa isa.nvsass::sm53 :hosts (:spv-float :spv-float-any)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th)
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
  :names (isa.nvsass::exit isa.nvsass::ldg isa.nvsass::red isa.nvsass::atom isa.nvsass::atom-cas))

(let ((x (make-sm53ldglle-xl)))
  (flet ((run-case (name items &optional (stage 0) (harness 1))
           (multiple-value-bind (words labels) (isa.nvsass:sm53-program items)
             (declare (ignore labels))
             (let ((n (length words)))
               (dotimes (i n) (setf (aref (sm53ldglle-code x) i) (aref words i)))
               (setf (sm53ldglle-stage x) stage)
               (let ((m (sm53ldglle-translate x n 0 harness)))
                 (format t "~A: ok=~D why=~D win=~D words>0=~D~%"
                         name (if (and (= (sm53ldglle-why x) 0) (> m 0)) 1 0)
                         (sm53ldglle-why x) (sm53ldglle-win-used x) (if (> m 0) 1 0)))))))
    (run-case "ldg-e-32"
              '((ldg :rd 13 :ra 12 :offset 12 :size 4 :e 1)
                (exit)))
    (run-case "ldg-e-64"
              '((ldg :rd 14 :ra 12 :offset 16 :size 5 :e 1)
                (exit)))
    (run-case "ldg-e-128"
              '((ldg :rd 4 :ra 12 :offset -16 :size 6 :e 1)
                (exit)))
    (run-case "ldg-u16" '((ldg :rd 4 :ra 12 :offset 2 :size 2 :e 1) (exit)))
    (run-case "ldg-rz" '((ldg :rd 4 :ra 255 :offset 16 :size 4 :e 0) (exit)))
    (run-case "red-add" '((red :ra 12 :rb 6 :offset 4 :op 0 :size 0 :e 1) (exit)))
    (run-case "atom-add" '((atom :rd 5 :ra 12 :rb 6 :offset 4 :op 0 :size 0 :e 1) (exit)))
    (run-case "atom-cas" '((atom-cas :rd 5 :ra 12 :rb 6 :offset 4 :size 0 :e 1) (exit)))))

;; only the hardware's fault is left out: a runtime test for what is not described, or illegal, still refuses
(dolist (kind '(:misaligned :not-described :illegal))
  (let ((core::*host-faultless* '(:misaligned)))
    (flet ((left-out-p (form)
             (multiple-value-bind (w env) (symexec (list form) '((x . a) (y . 0)))
               (and (null w) (equal env (nth-value 1 (symexec '((setq y (+ x 1))) '((x . a) (y . 0)))))))))
      (format t "~(~A~): left out ~A ~A~%" kind
              (left-out-p `(if (= x 0) (raise ,kind) (setq y (+ x 1))))
              (left-out-p `(if (= x 0) (setq y (+ x 1)) (raise ,kind)))))))

;; The pinned Vulkan spec promises no float controls. A layer fits exactly in f32,
;; while a register multiply still needs the device's float guarantees.
(define-spv-translator sm53spec :isa isa.nvsass::sm53 :hosts (:spv-float-flush :spv-float)
  :device-modes ()
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th)
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
  :names (isa.nvsass::exit isa.nvsass::texs isa.nvsass::fmul-r))

(flet ((probe (insn)
         (let ((x (make-sm53spec-xl))
               (words (isa.nvsass:sm53-program (list insn '(exit)))))
           (replace (sm53spec-code x) words)
           (setf (sm53spec-stage x) 1)
           (let ((n (sm53spec-translate x (length words) 0 0)))
             (if (plusp n) :ok (sm53spec-why x))))))
  (format t "pinned spec: TEXS array ~A, FMUL ~A~%"
          (probe '(texs :rd 0 :rd2 2 :ra 10 :rb 12 :offset 1 :ttype 8 :swz 4 :fp32 1 :pred 7))
          (probe '(fmul-r :rd 0 :ra 0 :rb 4 :pred 7))))
