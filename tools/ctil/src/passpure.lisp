;;;; passpure.lisp - forms with no effect, through the functions they call
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :ctil)

;; the walks: BOUND are the variables that the form itself binds
(defun pure-all-p (l fenv bound depth)
  (declare (type u32 l fenv bound depth))
  (let ((ok t))
    (declare (type boolean ok))
    (loop while (and ok (h-consp l)) do (setq ok (pure-p (hp-car l) fenv bound depth) l (hp-cdr l)))
    ok))

(defun pure-setq-p (a fenv bound depth)
  (declare (type u32 a fenv bound depth))
  (let ((ok t))
    (declare (type boolean ok))
    (loop while (and ok (h-consp a) (h-consp (hp-cdr a)))
          do (setq ok (and (hp-memq (hp-car a) bound) (pure-p (arg1 a) fenv bound depth)) a (hp-cdr (hp-cdr a))))
    ok))

(defun pure-let-p (f fenv bound depth)
  (declare (type u32 f fenv bound depth))
  (let ((l (arg1 f)) (nb bound) (ok t) (seq (op-is f (nm "LET*"))))
    (declare (type u32 l nb) (type boolean ok seq))
    (loop while (and ok (h-consp l))
          do (let ((x (hp-car l)))
               (declare (type u32 x))
               (when (h-consp x) (setq ok (pure-p (arg1 x) fenv (if seq nb bound) depth)))
               (setq nb (hp-cons (binding-name x) nb) l (hp-cdr l))))
    (and ok (pure-all-p (hp-cdr (hp-cdr f)) fenv nb depth))))

(defun pure-special-p (f fenv bound d)
  (declare (type u32 f fenv bound d))
  (let ((n (sym-name (hp-car f))) (a (hp-cdr f)))
    (declare (type u32 n a))
    (cond ((or (= n (nm "LET")) (= n (nm "LET*"))) (pure-let-p f fenv bound d))
          ((= n (nm "SETQ")) (pure-setq-p a fenv bound d))
          ((= n (nm "MULTIPLE-VALUE-BIND"))
           (and (pure-p (arg1 a) fenv bound d)
                (pure-all-p (hp-cdr (hp-cdr a)) fenv (bind-lambda-list (hp-car a) bound) d)))
          ((= n (nm "MACROLET")) (pure-all-p (hp-cdr a) (fenv-macrolet (hp-car a) fenv) bound d))
          ((or (= n (nm "BLOCK")) (= n (nm "RETURN-FROM")) (= n (nm "THE")) (= n (nm "EVAL-WHEN")))
           (pure-all-p (hp-cdr a) fenv bound d))
          ((or (= n (nm "IF")) (= n (nm "PROGN")) (= n (nm "LOCALLY")) (= n (nm "TAGBODY"))
               (= n (nm "MULTIPLE-VALUE-PROG1")) (= n (nm "MULTIPLE-VALUE-CALL")) (= n (nm "VALUES")))
           (pure-all-p a fenv bound d))
          (t nil)))) ; FLET, LABELS, CATCH, UNWIND-PROTECT, PROGV: not walked

(defconstant +pure-not-seen+ 0)
(defconstant +pure-no+ 1)
(defconstant +pure-yes+ 2 "or being walked: a call back into it is as the rest of it is")

(defun pure-function-p (op d)
  "a call of the function OP has no effect but its arguments'"
  (declare (type u32 op d))
  (cond ((/= (defhost-entry op) +absent+) nil)
        ((= (logand (sym-flags op) +sf-fbound+) 0) nil)
        ((= (h-kind (sym-fn op)) +k-prim+) (= (effect-prim-p (sym-fn op)) 0))
        ((/= (h-kind (sym-fn op)) +k-fn+) nil)
        ((/= (pure-memo op) +pure-not-seen+) (= (pure-memo op) +pure-yes+))
        (t
         (pure-memo-put op +pure-yes+)
         (let* ((fn (sym-fn op))
                (ok (and (/= (fn-body fn) +absent+)
                         (pure-all-p (body-forms (fn-body fn)) (fn-fenv fn) (bind-lambda-list (fn-params fn) (hp-empty)) d))))
           (declare (type u32 fn) (type boolean ok))
           (unless ok (pure-memo-put op +pure-no+))
           ok))))

(defun pure-p (f fenv bound depth)
  "F changes nothing and reaches nothing outside (it may read the state): no SETQ but of a variable it binds, no host
   function, no builtin that changes or makes something, and the same of each function it calls"
  (declare (type u32 f fenv bound depth))
  (cond
    ((not (h-consp f)) t)
    ((or (> depth 4000) (not (h-symbolp (hp-car f)))) nil)
    (t
     (let* ((op (hp-car f)) (n (sym-name op)) (a (hp-cdr f)) (d (+ depth 1)))
       (declare (type u32 op n a d))
       (cond
         ((or (= n (nm "QUOTE")) (= n (nm "DECLARE")) (= n (nm "GO"))) t)
         ((= n (nm "FUNCTION")) nil)
         ((= op (cl-sym "BYTE")) (pure-all-p a fenv bound d))
         ((/= (logand (sym-flags op) +sf-specop+) 0) (pure-special-p f fenv bound d))
         (t (let ((m (mexpand1 f fenv)))
              (declare (type u32 m))
              (if (/= m f)
                  (pure-p m fenv bound d)
                  (and (pure-function-p op d) (pure-all-p a fenv bound d))))))))))

(defun form-pure-p (f)
  "PURE-P of a form of the function being lowered"
  (declare (type u32 f))
  (pure-p f (cur-fenv) (hp-empty) (hp-length (hp-empty))))
