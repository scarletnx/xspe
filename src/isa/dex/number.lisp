;;;; number.lisp - Dalvik integer, IEEE and conversion effects [DEX039].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dex)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dex-wide (ty) (not (null (member ty '(:long :double :wide)))))
  (defun dex-fmt (ty) (case ty (:float :f32) (:double :f64)))
  (defun dex-source (ty i) (if (dex-wide ty) `(dex-pair ,i) `(reg v ,i)))

  (defun dex-conversion (src dst)
    (let* ((f (dex-fmt src)) (g (dex-fmt dst)) (n (if (dex-wide dst) 64 32))
           (bound (ash 1 (1- n))) (signed `(sext ,(if (dex-wide src) 64 32) x)))
      (cond ((and f g) `(fcvt ,g ,f :rne x))
            (f `(fcvt-to-int ,f :rtz x ,(- bound) ,(1- bound)))
            (g `(int-to-f ,g :rne ,signed))
            (t (ecase dst (:byte '(sext 8 x)) (:short '(sext 16 x)) (:char '(wrap 16 x))
                          ((:int :long) signed))))))

  (defun dex-float (op fmt)
    (ecase op
      (:neg `(fneg ,fmt x))
      (:add `(fadd ,fmt :rne x y)) (:sub `(fsub ,fmt :rne x y))
      (:mul `(fmul ,fmt :rne x y)) (:div `(fdiv ,fmt :rne x y))
      ;; IEEE remainder takes the nearest quotient. The Java quotient
      ;; truncates. If the sign changed, add one divisor magnitude back.
      (:rem `(let ((r (frem ,fmt x y)))
               (if (or (fnan-p ,fmt r) (fzero-p ,fmt r) (= (fsign ,fmt r) (fsign ,fmt x))) r
                   (fadd ,fmt :rne r (fcopysign ,fmt y x)))))
      ((:cmpl :cmpg)
       `(cond ((or (fnan-p ,fmt x) (fnan-p ,fmt y)) ,(if (eq op :cmpg) 1 -1))
              ((= 1 (flt ,fmt x y)) -1) ((= 1 (feq ,fmt x y)) 0) (t 1)))))

  (defun dex-integer (op w)
    (let ((sx `(sext ,w x)) (sy `(sext ,w y)) (shift `(logand y ,(1- w))))
      (ecase op
        (:neg '(- x)) (:not '(lognot x))
        (:add '(+ x y)) (:sub '(- x y)) (:rsub '(- y x)) (:mul '(* x y))
        ((:div :rem)
         `(if (and (= ,sx ,(- (ash 1 (1- w)))) (= ,sy -1))
              ,(if (eq op :div) 'x 0)
              (,(if (eq op :div) 'truncate 'rem) ,sx ,sy)))
        (:and '(logand x y)) (:or '(logior x y)) (:xor '(logxor x y))
        (:shl `(ash x ,shift)) (:shr `(ash ,sx (- ,shift))) (:ushr `(ash x (- ,shift)))
        (:cmp `(cond ((< ,sx ,sy) -1) ((> ,sx ,sy) 1) (t 0))))))

  (defun dex-number (key fmt)
    (destructuring-bind (op ty &optional dst) key
      (if (eq ty :to)
          `(let ((x ,(dex-source op 'b))) (dex-set a ,(dex-conversion op dst) ,(dex-wide dst)))
          (let* ((two (eq dst :2addr)) (unary (member op '(:neg :not)))
                 (wide (dex-wide ty)) (f (dex-fmt ty)) (w (if wide 64 32))
                 (rhs (cond ((eq fmt :22b) '(sext 8 c)) ((eq fmt :22s) '(sext 16 c))
                            (t (dex-source (if (member op '(:shl :shr :ushr)) :int ty) (if two 'b 'c)))))
                 (value (if f (dex-float op f) (dex-integer op w)))
                 (write `(dex-set a ,value ,(and wide (not (member op '(:cmp :cmpg :cmpl)))))))
            `(let ((x ,(dex-source ty (if two 'a 'b))) ,@(unless unary `((y ,rhs))))
               ,(if (and (not f) (member op '(:div :rem)))
                    `(if (= y 0) (raise :arithmetic) ,write) write)))))))
