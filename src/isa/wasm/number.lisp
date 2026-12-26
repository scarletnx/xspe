;;;; number.lisp - WebAssembly numeric operators and conversions [WASM3] 4.2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wasm-width (ty)
    (ecase ty (:i8 8) (:i16 16) ((:i32 :f32) 32) ((:i64 :f64) 64) (:v128 128)))

  (defun wasm-clamp-form (w signed expr)
    (let ((bound (ash 1 (if signed (1- w) w))))
      `(min ,(1- bound) (max ,(if signed (- bound) 0) ,expr))))

  (defun wasm-int (w op mode)
    (let* ((signed (eq mode :s)) (a (if signed `(sext ,w x) 'x)) (b (if signed `(sext ,w y) 'y))
           (k `(logand y ,(1- w))))
      (ecase op
        (:eqz '(b2i (= x 0))) (:eq '(b2i (= x y))) (:ne '(b2i (/= x y)))
        (:lt `(b2i (< ,a ,b))) (:gt `(b2i (> ,a ,b))) (:le `(b2i (<= ,a ,b))) (:ge `(b2i (>= ,a ,b)))
        (:clz `(clz ,w x)) (:ctz `(ctz ,w x)) (:popcnt `(popcnt ,w x))
        (:abs `(abs (sext ,w x))) (:neg '(- x))
        (:add '(+ x y)) (:sub '(- x y)) (:mul '(* x y))
        (:add_sat (wasm-clamp-form w signed `(+ ,a ,b))) (:sub_sat (wasm-clamp-form w signed `(- ,a ,b)))
        (:max `(max ,a ,b)) (:min `(min ,a ,b)) (:avgr '(ash (+ x y 1) -1))
        ((:q15mulr_sat :relaxed_q15mulr) (wasm-clamp-form w t `(ash (+ (* ,a ,b) #x4000) -15)))
        ((:div :rem)
         `(cond ((= y 0) (trap-value :divide-error))
                ,@(when (and signed (eq op :div))
                    `(((and (= x ,(ash 1 (1- w))) (= y ,(ones w))) (trap-value :overflow))))
                (t (,(if (eq op :div) 'truncate 'rem) ,a ,b))))
        (:and '(logand x y)) (:or '(logior x y)) (:xor '(logxor x y))
        (:not `(wrap ,w (lognot x))) (:andnot `(logand x (wrap ,w (lognot y))))
        ((:bitselect :relaxed_laneselect) `(logior (logand x z) (logand y (wrap ,w (lognot z)))))
        (:shl `(ash x ,k)) (:shr `(ash ,a (- ,k))) (:rotl `(rotl ,w x ,k)) (:rotr `(rotr ,w x ,k))
        (:extend `(sext ,(parse-integer (symbol-name mode)) x)))))

  (defun wasm-float (f op)
    (ecase op
      (:eq `(feq ,f x y)) (:ne `(- 1 (feq ,f x y)))
      (:lt `(flt ,f x y)) (:gt `(flt ,f y x)) (:le `(fle ,f x y)) (:ge `(fle ,f y x))
      (:neg `(fneg ,f x)) (:abs `(fabs ,f x)) (:sqrt `(fsqrt ,f :rne x))
      (:ceil `(fround-int ,f :rup x)) (:floor `(fround-int ,f :rdn x))
      (:nearest `(fround-int ,f :rne x)) (:trunc `(fround-int ,f :rtz x))
      (:add `(fadd ,f :rne x y)) (:sub `(fsub ,f :rne x y))
      (:mul `(fmul ,f :rne x y)) (:div `(fdiv ,f :rne x y))
      (:copysign `(fcopysign ,f x y))
      ((:min :relaxed_min) `(fmin ,f x y)) ((:max :relaxed_max) `(fmax ,f x y))
      (:pmin `(if (= (flt ,f y x) 1) y x)) (:pmax `(if (= (flt ,f x y) 1) y x))
      ;; the first of each relaxed choice, the deterministic profile's ([WASM3] 4.3.2, 4.3.5): two roundings
      (:relaxed_madd `(fadd ,f :rne (fmul ,f :rne x y) z))
      (:relaxed_nmadd `(fadd ,f :rne (fmul ,f :rne (fneg ,f x) y) z))))

  (defun wasm-convert (dst src op flags)
    (let* ((signed (member :s flags)) (w (wasm-width dst)) (sw (wasm-width src))
           (n (ash 1 (if signed (1- w) w))) (lo (if signed (- n) 0)) (hi (1- n))
           (a (if signed `(sext ,sw x) 'x)))
      (ecase op
        ((:reinterpret :wrap) 'x) (:extend a)
        ((:demote :promote) `(fcvt ,dst ,src :rne x))
        (:convert `(int-to-f ,dst :rne ,a))
        ((:trunc_sat :relaxed_trunc) `(fcvt-to-int ,src :rtz x ,lo ,hi))
        (:trunc
         `(let ((i (fcvt-to-int ,src :rtz x ,(1- lo) ,n)))
            (cond ((fnan-p ,src x) (trap-value :invalid-conversion))
                  ((or (< i ,lo) (> i ,hi)) (trap-value :overflow))
                  (t i)))))))

  (defun wasm-scalar (ty op mode)
    (if (member ty '(:f32 :f64)) (wasm-float ty op) (wasm-int (wasm-width ty) op mode)))

  (defun wasm-number (key)
    (destructuring-bind (kind ty op &optional mode sign) key
      (let ((w (wasm-width ty)) (two (member kind '(:binop :relop))))
        (if (eq kind :cvtop)
            `(effect (a) (let ((x (wrap ,(wasm-width op) a)))
                           (wrap ,w ,(wasm-convert ty op mode (list sign)))))
            `(effect ,(if two '(a b) '(a))
               (let ((x (wrap ,w a)) ,@(when two `((y (wrap ,w b)))))
                 (wrap ,w ,(wasm-scalar ty op mode)))))))))
