;;;; refusal_walk.lisp - macro-expanding walker safety for local bindings and non-call slots
;;;;   in core::plan-set-collect-core-ops (src/core/refusal.lisp) and core:fp-prune-unused-seeds
;;;;   (src/core/fmode.lisp), including real m68000 WITH-EA / MACROLET %EA-FIELDS bodies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.refusal-walk
  (:use :cl :core))

(in-package :test.refusal-walk)

(defun rw-check (what got want)
  (format t "~A ~A~@[: ~S~]~%" (if (equal got want) "ok" "FAIL") what (and (not (equal got want)) got)))

(defun collect-ops (form)
  (let ((tbl (make-hash-table :test 'eq))
        (out nil))
    (core::plan-set-collect-core-ops form tbl t)
    (maphash (lambda (k v) (declare (ignore v)) (push k out)) tbl)
    (sort out #'string< :key #'symbol-name)))

;; 0-arg global macro in a non-:cl / non-:core package, mirroring isa.m68k::%ea-fields
(defmacro rw-zero-arg () ''())

;; Wrapper macro expanding to a MACROLET shadowing rw-zero-arg (mirrors isa.m68k::with-ea)
(defmacro rw-with-local (&body body)
  `(let ((loc 0))
     (macrolet ((rw-zero-arg () ''((loc em . er))))
       ,@body)))

;; ---- 1. Real m68000 DEFINSNs (every instruction, including WITH-EA / MACROLET %EA-FIELDS) ----
(let* ((insns (core:isa-insn-list 'isa.m68k::m68000))
       (ea-count 0)
       (ops-seen 0))
  (dolist (insn insns)
    (let* ((body (core:insn-body insn))
           (tbl (make-hash-table :test 'eq)))
      (labels ((has-with-ea-p (x)
                 (and (consp x)
                      (or (eq (car x) 'isa.m68k::with-ea)
                          (has-with-ea-p (car x))
                          (has-with-ea-p (cdr x))))))
        (when (has-with-ea-p body)
          (incf ea-count)))
      (let ((core:*isa-context* 'isa.m68k::m68000))
        (core::plan-set-collect-core-ops body tbl t))
      (when (> (hash-table-count tbl) 0)
        (incf ops-seen))))
  (rw-check "m68000 has with-ea instructions" (> ea-count 20) t)
  (rw-check "plan-set-collect-core-ops walks every m68000 instruction without error"
            (and (> (length insns) 50) (> ops-seen 50)) t))

;; ---- 2. Synthetic plan-set-collect-core-ops edge cases ----
(rw-check "macrolet shadowing 0-arg global macro does not crash and collects body ops"
          (collect-ops '(rw-with-local (rw-zero-arg (core:clmul a b))))
          '(core:clmul))

(rw-check "symbol-macrolet binding list is not walked as a call"
          (collect-ops '(symbol-macrolet ((rw-zero-arg (core:clmul 1 2))) (core:popcnt x)))
          '(core:popcnt))

(rw-check "flet shadowing 0-arg global macro walks def body and call args without expanding global"
          (collect-ops '(flet ((rw-zero-arg (a b) (core:clmul a b)))
                          (rw-zero-arg (core:popcnt x) y)))
          '(core:clmul core:popcnt))

(rw-check "labels recursive shadowed call does not expand global macro"
          (collect-ops '(labels ((rw-zero-arg (a b) (if (= a 0) (core:clz b) (rw-zero-arg 0 b))))
                          (rw-zero-arg x (core:ctz y))))
          '(core:clz core:ctz))

(rw-check "case/ecase key list starting with 0-arg global macro symbol is not expanded"
          (collect-ops '(ecase x
                          ((rw-zero-arg other) (core:clmul a b))
                          (foo (core:popcnt c))))
          '(core:clmul core:popcnt))

(rw-check "let binding with bare 0-arg global macro symbol init-form is not called"
          (collect-ops '(let ((v rw-zero-arg)) (core:clmul v 1)))
          '(core:clmul))

(rw-check "lambda, function, the, multiple-value-bind, dotimes skip non-call slots"
          (collect-ops '(progn
                          (funcall #'(lambda (rw-zero-arg) (core:clmul rw-zero-arg 1)) x)
                          (the (rw-zero-arg 32) (core:popcnt y))
                          (multiple-value-bind (rw-zero-arg b) (core:clz z) (core:ctz b))
                          (dotimes (rw-zero-arg 4) (core:bitrev w))))
          '(core:bitrev core:clmul core:clz core:ctz core:popcnt))

;; ---- 3. core:fp-prune-unused-seeds (src/core/fmode.lisp) local-binding & key-list safety ----
(defisa rw-fp-isa :width 32 :endian :little)
(deffloat-mode rw-fp-isa :fpcr
  :control (fpcr (fz 24 1) (dn 25 1) (fz16 19 1)) :reset 0)
(core::register-insn 'rw-fp-isa 'rw-fp-op "000000000000000000000000000000 ftype:2"
                     nil nil '((core:wrap 32 0)) nil nil)

(let* ((insn (first (core:isa-insn-list 'rw-fp-isa)))
       (s-fz   '(core:seed fpcr 24 1 0))
       (s-dn   '(core:seed fpcr 25 1 0))
       (s-fz16 '(core:seed fpcr 19 1 0))
       (all    (list s-fz s-dn s-fz16)))
  ;; (a) Unused macrolet shadowing 0-arg global macro (like with-ea %ea-fields): no crash, prunes unused bits
  (rw-check "fp-prune: macrolet binding 0-arg global macro (uncalled) prunes cleanly"
            (core:fp-prune-unused-seeds 'rw-fp-isa insn all all nil
              '((rw-with-local (core::bit-at (core::reg fpcr) 24))))
            (list s-fz))
  ;; (b) Called macrolet macro: no crash (does NOT expand global 0-arg macro) and fails closed (keeps all 3 seeds)
  (rw-check "fp-prune: called macrolet macro fails closed without expanding global"
            (length (core:fp-prune-unused-seeds 'rw-fp-isa insn all all nil
                      '((macrolet ((rw-zero-arg (x) `(+ ,x 1)))
                          (rw-zero-arg 1)))))
            3)
  ;; (c) symbol-macrolet referencing shadowed symbol: no crash and fails closed (keeps all 3 seeds)
  (rw-check "fp-prune: symbol-macrolet reference fails closed without crashing on binding"
            (length (core:fp-prune-unused-seeds 'rw-fp-isa insn all all nil
                      '((symbol-macrolet ((rw-zero-arg (core::bit-at (core::reg fpcr) 19)))
                          rw-zero-arg))))
            3)
  ;; (d) flet/labels shadowing 0-arg global macro: walks local body, keeps bit 24, prunes bits 19 & 25
  (rw-check "fp-prune: flet shadowing 0-arg global macro tracks body bit reads and prunes unused"
            (core:fp-prune-unused-seeds 'rw-fp-isa insn all all nil
              '((flet ((rw-zero-arg (x y) (+ x y (core::bit-at (core::reg fpcr) 24))))
                  (rw-zero-arg 1 2))))
            (list s-fz))
  ;; (e) ecase key list with 0-arg global macro symbol: no crash, keeps bit 25, prunes bits 19 & 24
  (rw-check "fp-prune: ecase key list with 0-arg global macro symbol does not crash"
            (core:fp-prune-unused-seeds 'rw-fp-isa insn all all nil
              '((ecase ftype
                  ((rw-zero-arg 0) (core::bit-at (core::reg fpcr) 25))
                  (1 0))))
            (list s-dn)))
