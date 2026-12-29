;;;; ibranch.lisp - indirect targets without class or vtable information
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(define-rtti ib :abi aapcs64 :read img-read :classes 8 :vtables 8 :bases 8 :sites 8)
(img-clear 0)
(ib-reset)
(ib-ranges #x100000 #x104000 #x101000 #x103000 #x100000 #x101000)
(img-put 8 #x102008 #x100040)
(img-put 8 #x103008 #x100060)
(img-put 8 #x103018 0)
(img-put 8 #x103028 #x102000)

(in-package :rec)
(define-rec-branch-fold plain :isa isa.a64::a64 :decode isa.a64:a64-decode)
(define-rec-branch-fold image :isa isa.a64::a64 :decode isa.a64:a64-decode :rtti core::ib :abi aapcs64)

;; A spliced trace, hook, predicate or existing exit invalidates either kind of fold.
(format t "exit eligibility ~S~%"
        (list (dv-exit-context-p 0 0 0 0) (dv-exit-context-p 1 0 0 0) (dv-exit-context-p 0 1 0 0)
              (dv-exit-context-p 0 0 1 0) (dv-exit-context-p 0 0 0 1)))
(let ((ctrl (find-control 'isa.a64::a64)))
  (format t "automatic fold, straight and delayed ~S~%"
          (list (dv-auto-fold-p ctrl 32 'isa.a64::a64)
                (dv-auto-fold-p (list* :delay 1 ctrl) 32 'isa.a64::a64))))

(defun ib-word (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))

(dolist (a '(#x100020 #x102000 #x103000 #x103010 #x103020 #x104000))
  (plain-begin)
  (image-begin)
  (let ((pc #x100800) (p 0) (q 0))
    (dolist (word (append (list (ib-word 'isa.a64::movz-64 :rd 1 :imm16 (ldb (byte 16 0) a) :hw 0)
                                (ib-word 'isa.a64::movk-64 :rd 1 :imm16 (ldb (byte 16 16) a) :hw 1))
                          (unless (= a #x100020) (list (ib-word 'isa.a64::ldr-64-uimm :rt 1 :rn 1 :imm12 1)))
                          (list (ib-word 'isa.a64::blr :rn 1))))
      (setq p (plain-step word pc) q (image-step word pc) pc (+ pc 4)))
    (format t "#x~X: registers ~D #x~X, image ~D #x~X~%" a p plain-target q image-target)))

;; Pretranslation (*rec-fold-no-sample* = 1) must not sample writable slots even when holding code.
(let ((*rec-fold-no-sample* 1) (pc #x100800) (q 0))
  (image-begin)
  (dolist (word (list (ib-word 'isa.a64::movz-64 :rd 1 :imm16 #x3000 :hw 0)
                      (ib-word 'isa.a64::movk-64 :rd 1 :imm16 #x0010 :hw 1)
                      (ib-word 'isa.a64::ldr-64-uimm :rt 1 :rn 1 :imm12 1)
                      (ib-word 'isa.a64::blr :rn 1)))
    (setq q (image-step word pc) pc (+ pc 4)))
  (format t "pretranslate #x103000: image ~D #x~X~%" q image-target))
